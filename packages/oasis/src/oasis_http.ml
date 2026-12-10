open Std
open Std.Collections

(** HTTP front: auth middleware (spec §5.1), CORS and the Trail route table. *)

module Trail = Oasis_net.Trail
module Json = Std.Data.Json

open Oasis_state
open Oasis_ws
open Oasis_upstream
open Oasis_decisions
open Oasis_conductor
open Oasis_exec_agent
open Oasis_exec_account
open Oasis_api
open Oasis_mcp_tools

(* ---------- auth (spec §5.1) ---------- *)

let bearer_of = fun header ->
  let h = String.trim header in
  if String.starts_with ~prefix:"Bearer " h then
    Some (String.trim (String.sub h ~offset:7 ~len:(String.length h - 7)))
  else None

let host_of_authority = fun authority ->
  if String.starts_with ~prefix:"[" authority then
    match String.split ~by:"]" authority with
    | h :: _ -> String.sub h ~offset:1 ~len:(String.length h - 1)
    | [] -> authority
  else
    match String.split ~by:":" authority with
    | h :: _ -> h
    | [] -> authority

let header_nonempty = fun ctx name ->
  match get_header ctx name with
  | Some s -> not (String.equal (String.trim s) "")
  | None -> false

let request_host = fun ctx ->
  match get_header ctx "host" with
  | Some h -> host_of_authority (String.trim h)
  | None -> ""

(** A browser on this Mac uses a loopback Host and no Cloudflare header.
    The phone comes through the tunnel, which keeps the public Host and sets
    [CF-Connecting-IP]. Only that path must present the bearer. *)
let token_required = fun ctx ->
  header_nonempty ctx "cf-connecting-ip" || not (Oasis_config.is_loopback_host (request_host ctx))

(** A browser [Origin] the token-less path accepts: none, a loopback host,
    or one listed in [server.allowed_origins]. A listed origin has to match
    the header in full (scheme, host and port), so a private reverse proxy in
    front of the loopback port can serve the dashboard without opening the
    gateway to every other page. *)
let origin_allowed = fun (cfg : Oasis_config.t) ctx ->
  match get_header ctx "origin" with
  | None -> true
  | Some origin ->
      let authority =
        match String.split ~by:"://" origin with
        | [ _; rest ] -> rest
        | _ -> origin
      in
      if Oasis_config.is_loopback_host (host_of_authority authority) then true
      else List.any cfg.allowed_origins ~fn:(String.equal (String.trim origin))

(** With a token configured, a public or tunneled request needs
    [Authorization: Bearer] ([?token=] for the WebSocket, which browsers can't
    send headers on). A page opened on this machine does not. Without a token,
    or for that local page, only loopback peers get through, and a browser
    [Origin] must name a loopback host or be listed in
    [server.allowed_origins], so other web pages (or DNS rebinding) can't
    drive the agents via the permissive CORS headers. *)
let use_auth = fun (state : state) (ctx : Trail.ctx) ->
  let path = Net.Uri.path (Net.Http.Request.uri ctx.req) in
  let deny status reason =
    Trail.json ~status ctx (Json.obj [ ("error", Json.obj [ ("message", Json.string reason); ("type", Json.string "oasis_auth") ]) ])
  in
  let allow_local () =
    if not (Oasis_config.is_loopback_host (Net.Addr.ip ctx.peer)) then
      deny Net.Http.Status.Forbidden "non-loopback peer and no server.auth_token_env configured"
    else if origin_allowed (Sync.Atomic.get state.config) ctx then ctx
    else
      let origin = match get_header ctx "origin" with Some o -> o | None -> "" in
      deny Net.Http.Status.Forbidden ("cross-origin request from " ^ origin)
  in
  if Net.Http.Method.equal (Net.Http.Request.method_ ctx.req) Net.Http.Method.Options then ctx
  else if String.equal path "/" then ctx
  else
    match Oasis_config.auth_token (Sync.Atomic.get state.config) with
    | Some token when token_required ctx -> (
        let presented =
          match get_header ctx "authorization" |> Option.and_then ~fn:bearer_of with
          | Some t -> Some t
          | None -> if String.equal path "/ws" then query_param ctx "token" else None
        in
        match presented with
        | Some t when constant_time_equal t token -> ctx
        | Some _ -> deny Net.Http.Status.Unauthorized "invalid token"
        | None -> deny Net.Http.Status.Unauthorized "missing bearer token"
      )
    | Some _
    | None ->
        allow_local ()

let use_cors_with_auth = fun ctx ->
  ctx
  |> Trail.put_resp_header ~name:"Access-Control-Allow-Origin" ~value:"*"
  |> Trail.put_resp_header ~name:"Access-Control-Allow-Methods" ~value:"GET, POST, OPTIONS"
  |> Trail.put_resp_header
    ~name:"Access-Control-Allow-Headers"
    ~value:"Content-Type, Authorization, X-Oasis-Category, X-Oasis-Goal, X-Oasis-Mode, X-Oasis-Session, X-Oasis-Workdir, X-Oasis-Source-Repo, X-Oasis-Agent, X-Oasis-Thread, X-Oasis-Resume, X-Oasis-Committee, X-Oasis-Race"

let build_trail = fun (state : state) ->
  Trail.pipeline
    [
      Trail.use_server_header "Oasis/0.2 (Riot; Nomad; Trail)";
      (* auth before CORS: 401/403 bodies must not carry the permissive
         Access-Control-Allow-Origin header *)
      use_auth state;
      use_cors_with_auth;
      Trail.router
        [
          Trail.get "/" (fun ctx -> Trail.html ctx Oasis_dashboard.index_html);
          Trail.get "/v1/models" (handle_list_models state);
          Trail.post "/v1/chat/completions" (handle_chat state);
          Trail.post "/mcp" (handle_mcp state);
          Trail.get "/mcp" (fun ctx ->
            Trail.json
              ~status:Net.Http.Status.MethodNotAllowed
              ctx
              (Json.obj
                [
                  ("error", Json.string "MCP uses POST (Streamable HTTP)");
                ]));
          Trail.get "/api/health" (handle_health state);
          Trail.get "/api/accounts" (handle_list_accounts state);
          Trail.get "/api/decisions" (handle_list_decisions state);
          Trail.get "/api/ledger" (handle_list_ledger state);
          Trail.post "/api/reload" (handle_reload state);
          Trail.get "/api/reload" (fun ctx ->
            Trail.json
              ~status:Net.Http.Status.MethodNotAllowed
              ctx
              (Json.obj [ ("error", Json.string "use POST /api/reload") ]));
          Trail.get "/api/inbox" (handle_list_inbox state);
          Trail.get "/api/agents" (handle_list_agents state);
          Trail.post "/api/agents/unpark" (handle_unpark_agent state);
          Trail.get "/api/activity" (handle_list_activity state);
          Trail.get "/api/activity/search" (handle_activity_search state);
          Trail.get "/api/activity/session" (handle_activity_session state);
          Trail.get "/api/requests" (handle_list_requests state);
          Trail.get "/api/feed" (handle_list_feed state);
          Trail.get "/api/feed/task" (handle_feed_task state);
          Trail.post "/api/feed/rate" (handle_rate_task state);
          Trail.post "/api/feed/cancel" (handle_cancel_task state);
          Trail.get "/api/threads" (handle_list_threads state);
          Trail.get "/api/thread" (handle_get_thread state);
          Trail.get "/api/workspace" (handle_workspace state);
          Trail.get "/api/workspace/git" (handle_workspace_git state);
          Trail.get "/api/workspace/diff" (handle_workspace_diff state);
          Trail.get "/api/workspace/repo" (handle_workspace_repo state);
          Trail.post "/api/workspace/setup" (handle_workspace_setup state);
          Trail.get "/api/thread/race" (handle_thread_race state);
          Trail.get "/api/thread/race/diff" (handle_thread_race_diff state);
          Trail.get "/api/thread/review" (handle_list_reviews state);
          Trail.post "/api/thread/review" (handle_post_review state);
          Trail.post "/api/thread/review/resolve" (handle_resolve_reviews state);
          Trail.get "/api/needs" (handle_needs state);
          Trail.get "/api/notify" (handle_notify_status state);
          Trail.post "/api/notify/test" (handle_notify_test state);
          Trail.post "/api/gate/answer" (handle_gate_answer state);
          Trail.post "/api/gate/cancel" (handle_gate_cancel state);
          Trail.get "/api/approvals" (handle_list_approvals state);
          Trail.post "/api/approval/decide" (handle_approval_decide state);
          Trail.get "/api/thread/queue" (handle_thread_queue state);
          Trail.post "/api/thread/queue/remove" (handle_remove_queued state);
          Trail.post "/api/thread/delete" (handle_delete state);
          Trail.get "/api/workspace/file" (handle_workspace_file state);
          Trail.get "/api/alerts" (handle_list_alerts state);
          Trail.post "/api/inbox/reply" (handle_inbox_reply state);
          Trail.get "/api/app-usage" (fun ctx -> Trail.json ctx (Oasis_observe.status_json ()));
          Trail.get "/api/setup/scan" (Oasis_setup_api.handle_scan state);
          Trail.post "/api/setup/verify" (Oasis_setup_api.handle_verify state);
          Trail.post "/api/setup/apply" (Oasis_setup_api.handle_apply state);
          Trail.ws
            "/ws"
            (fun stream accept_key ->
              let welcome =
                Json.obj
                  [
                    ("type", Json.string "ws_connected");
                    ("protocol", Json.string "RFC6455");
                  ]
              in
              let _ = Oasis_net.Trail.Ws.send_text stream (Json.to_string welcome) in
              ());
        ];
    ]
