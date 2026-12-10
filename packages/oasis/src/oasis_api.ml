open Std
open Std.Collections

(** Admin JSON endpoints under [/api]. *)

module Trail = Oasis_net.Trail
module Json = Std.Data.Json

open Oasis_state
open Oasis_ws
open Oasis_upstream
open Oasis_decisions
open Oasis_conductor
open Oasis_exec_agent
open Oasis_exec_account

let handle_list_requests = fun (state : state) (ctx : Trail.ctx) ->
  let path = audit_file state in
  match Fs.read_to_string (Path.from_string path |> Result.unwrap) with
  | Error _ -> Trail.json ctx (Json.obj [ ("requests", Json.array []) ])
  | Ok content ->
      let lines = String.split ~by:"\n" content in
      let items =
        List.filter_map lines ~fn:(fun l ->
          if String.is_empty l then None
          else Json.from_string l |> Result.to_option)
        |> List.rev |> List.take ~len:50
      in
      Trail.json ctx (Json.obj [ ("requests", Json.array items) ])


(* ---------- admin handlers ---------- *)

let handle_list_models = fun (state : state) (ctx : Trail.ctx) ->
  let config = Sync.Atomic.get state.config in
  let models =
    List.map
      config.Oasis_config.kb
      ~fn:(fun m ->
        Json.obj
          [
            ("name", Json.string m.Oasis_kb.name);
            ("tier", Json.int m.Oasis_kb.tier);
            ("context_window", Json.int m.Oasis_kb.context_window);
            ("max_output", Json.int m.Oasis_kb.max_output);
            ("latency", Json.string (Oasis_kb.latency_to_string m.Oasis_kb.latency));
            (
              "strengths",
              Json.array (List.map m.Oasis_kb.strengths ~fn:Json.string)
            );
            (
              "weaknesses",
              Json.array (List.map m.Oasis_kb.weaknesses ~fn:Json.string)
            );
          ])
  in
  Trail.json ctx (Json.obj [ ("object", Json.string "list"); ("data", Json.array models) ])

let handle_list_accounts = fun (state : state) (ctx : Trail.ctx) ->
  let config = Sync.Atomic.get state.config in
  let accounts =
    List.map
      config.Oasis_config.accounts
      ~fn:(fun a ->
        let spent = Oasis_ledger.month_spent state.ledger a.Oasis_config.name in
        let budget = a.Oasis_config.monthly_budget_nano in
        let s = Oasis_signals.get state.signals a.Oasis_config.name in
        let breaker_str =
          match s.Oasis_signals.breaker with
          | Oasis_signals.Closed -> "closed"
          | Oasis_signals.Half_open -> "half_open"
          | Oasis_signals.Open_until _ -> "open"
        in
        Json.obj
          [
            ("name", Json.string a.Oasis_config.name);
            ("provider", Json.string a.Oasis_config.provider);
            ("base_url", Json.string a.Oasis_config.base_url);
            (
              "models",
              Json.array (List.map a.Oasis_config.models ~fn:Json.string)
            );
            ("enabled", Json.bool a.Oasis_config.enabled);
            ("day_requests", Json.int (Oasis_ledger.day_requests state.ledger a.Oasis_config.name));
            ("daily_limit", Json.int a.Oasis_config.daily_limit);
            ("month_spent_usd", Json.string (Oasis_ledger.format_usd spent));
            (
              "month_budget_usd",
              if budget > 0 then
                Json.string (Oasis_ledger.format_usd budget)
              else
                Json.string "unlimited"
            );
            ("latency_ema_ms", Json.int s.Oasis_signals.latency_ema_ms);
            ("total_requests", Json.int s.Oasis_signals.total_requests);
            ("in_flight", Json.int s.Oasis_signals.in_flight);
            ("breaker", Json.string breaker_str);
            ("requests_in_window", Json.int s.Oasis_signals.requests_in_window);
            (
              "parked_until_ms",
              if Oasis_signals.is_parked s (Oasis_signals.now_ms ()) then Json.int s.Oasis_signals.parked_until_ms
              else Json.null
            );
            ("auth_invalid", Json.bool s.Oasis_signals.auth_invalid);
            ("supports_prefill", Json.bool a.Oasis_config.supports_prefill);
            (
              "last_error",
              match s.Oasis_signals.last_error with Some e -> Json.string e | None -> Json.null
            );
          ])
  in
  Trail.json
    ctx
    (Json.obj
      [
        ("accounts", Json.array accounts);
        ("cost_routing_effective", Json.bool (Oasis_router.cost_routing_effective config));
      ])

let handle_list_decisions = fun (state : state) (ctx : Trail.ctx) ->
  let limit =
    query_param ctx "limit" |> Option.and_then ~fn:Int.from_string_opt
    |> Option.unwrap_or ~default:200 |> max 1 |> min decisions_keep
  in
  Trail.json
    ctx
    (Json.obj
      [
        ("schema", Json.int Oasis_router.decision_schema);
        ("decisions", Json.array (decisions_json state ~limit));
      ])

let handle_list_ledger = fun (state : state) (ctx : Trail.ctx) ->
  let entries = Oasis_ledger.recent state.ledger ~len:100 in
  Trail.json
    ctx
    (Json.obj
      [
        (
          "entries",
          Json.array
            (List.map
              entries
              ~fn:(fun u ->
                Json.obj
                  [
                    ("seq", Json.int u.Oasis_ledger.seq);
                    ("account", Json.string u.Oasis_ledger.account);
                    ("model", Json.string u.Oasis_ledger.model);
                    ("in_tokens", Json.int u.Oasis_ledger.in_tokens);
                    ("out_tokens", Json.int u.Oasis_ledger.out_tokens);
                    ("cost_usd", Json.string (Oasis_ledger.format_usd u.Oasis_ledger.cost_nano));
                    ("latency_ms", Json.int u.Oasis_ledger.latency_ms);
                    ("status", Json.string u.Oasis_ledger.status);
                  ]))
        )
      ])

let discover_home = fun (state : state) ->
  let config = Sync.Atomic.get state.config in
  let from_agents =
    List.filter_map config.Oasis_config.agents ~fn:(fun a ->
      if String.is_empty a.Oasis_agent.home then None else Some a.Oasis_agent.home)
    |> List.head
  in
  match from_agents with
  | Some h -> h
  | None -> (
      match Env.var Env.String ~name:"REAL_HOME" with
      | Some h -> h
      | None -> Oasis_config.user_home ()
    )

let handle_list_agents = fun (state : state) (ctx : Trail.ctx) ->
  let home = discover_home state in
  let statuses = Oasis_discover.scan ~home in
  let config = Sync.Atomic.get state.config in
  let configured =
    List.map config.Oasis_config.agents ~fn:(fun a ->
      let s = Oasis_signals.get state.signals a.Oasis_agent.name in
      let now = Oasis_signals.now_ms () in
      let adapter = Oasis_agent.adapter_of a in
      Json.obj
        [
          ("name", Json.string a.Oasis_agent.name);
          ("command", Json.string a.Oasis_agent.command);
          ("enabled", Json.bool a.Oasis_agent.enabled);
          ("tier", Json.int a.Oasis_agent.tier);
          ("strengths", Json.array (List.map a.Oasis_agent.strengths ~fn:Json.string));
          ("adapter", Oasis_adapter.adapter_json adapter);
          ("latency_ema_ms", Json.int s.Oasis_signals.latency_ema_ms);
          ("in_flight", Json.int s.Oasis_signals.in_flight);
          ("total_requests", Json.int s.Oasis_signals.total_requests);
          ("consecutive_failures", Json.int s.Oasis_signals.consecutive_failures);
          (
            "breaker",
            Json.string
              (match s.Oasis_signals.breaker with
               | Oasis_signals.Closed -> "closed"
               | Oasis_signals.Half_open -> "half_open"
               | Oasis_signals.Open_until _ -> "open")
          );
          (
            "parked_until_ms",
            if Oasis_signals.is_parked s now then Json.int s.Oasis_signals.parked_until_ms
            else Json.null
          );
          ("quota_parked", Json.bool (Oasis_signals.is_parked s now));
          ("last_error", match s.Oasis_signals.last_error with Some e -> Json.string e | None -> Json.null);
        ])
  in
  Trail.json
    ctx
    (Json.obj
      [
        ("agents", Json.array (List.map statuses ~fn:Oasis_discover.status_json));
        ("configured", Json.array configured);
      ])

(** POST /api/agents/unpark {"agent"}: clears a quota park and makes that
    agent's pending quota continuations eligible now. Used when the user
    knows the subscription window reopened early. *)
let handle_unpark_agent = fun (state : state) (ctx : Trail.ctx) ->
  let body = parse_json_body ctx in
  let agent =
    Json.get_field "agent" body |> Option.and_then ~fn:Json.get_string
    |> Option.map ~fn:String.trim |> Option.unwrap_or ~default:""
  in
  if String.is_empty agent then
    Trail.json ~status:Net.Http.Status.BadRequest ctx
      (Json.obj [ ("error", Json.string "缺少 agent") ])
  else
    let _ =
      Oasis_signals.update state.signals agent ~fn:(fun s ->
        { s with Oasis_signals.parked_until_ms = 0 })
    in
    Oasis_signals.save_parked state.signals ~path:(parked_file state);
    ConcurrentHashMap.values state.threads
    |> List.for_each ~fn:(fun th ->
           Oasis_thread.expedite_quota state.threads ~id:th.Oasis_thread.id ~agent);
    Oasis_thread.save state.threads ~path:(threads_file state);
    broadcast_event state ~type_:"agent_unparked" ~request_id:""
      ~data:(Json.obj [ ("agent", Json.string agent) ]);
    Oasis_queue.drain_all state;
    Trail.json ctx
      (Json.obj
        [
          ("ok", Json.bool true);
          ("agent", Json.string agent);
          ("parked_until_ms", Json.null);
        ])

let handle_list_feed = fun (state : state) (ctx : Trail.ctx) ->
  let limit =
    query_param ctx "limit" |> Option.and_then ~fn:Int.from_string_opt
    |> Option.unwrap_or ~default:100 |> max 1 |> min Oasis_feed.keep
  in
  Trail.json
    ctx
    (Json.obj
      [ ("tasks", Json.array (List.map (Oasis_feed.recent state.feed ~limit) ~fn:Oasis_feed.summary_json)) ])

let handle_feed_task = fun (state : state) (ctx : Trail.ctx) ->
  match query_param ctx "id" |> Option.and_then ~fn:(Oasis_feed.find state.feed) with
  | Some t -> Trail.json ctx (Oasis_feed.detail_json t)
  | None ->
      Trail.json
        ~status:Net.Http.Status.NotFound
        ctx
        (Json.obj [ ("error", Json.string "unknown task (the feed keeps the newest tasks in memory only)") ])

(** POST {"id", "rating": 1 | -1 | 0}: the user's verdict on a finished task
    feeds the executor's learned quality for that category (0 withdraws). *)
(** GET /api/threads?limit=: recent conversations, newest first. *)
let handle_list_threads = fun (state : state) (ctx : Trail.ctx) ->
  let limit = query_param ctx "limit" |> Option.and_then ~fn:Int.from_string_opt |> Option.unwrap_or ~default:50 in
  Trail.json ctx
    (Json.obj [ ("threads", Json.array (List.map (Oasis_thread.recent state.threads ~limit) ~fn:Oasis_thread.summary_json)) ])

(** GET /api/thread?id=: every turn of one conversation. *)
let handle_get_thread = fun (state : state) (ctx : Trail.ctx) ->
  match query_param ctx "id" |> Option.and_then ~fn:(Oasis_thread.get state.threads) with
  | Some th -> Trail.json ctx (Oasis_thread.to_json th)
  | None -> Trail.json ~status:Net.Http.Status.NotFound ctx (Json.obj [ ("error", Json.string "没有这个对话") ])

(** A directory the user pointed an agent at, recorded on the conversation
    or on the task. The sandbox directory under the workspace root is not
    one of these. *)
let recorded_workdir = fun (state : state) ~id ->
  let config = Sync.Atomic.get state.config in
  let sandbox = Oasis_workspace.dir_of config ~id in
  let explicit d = if String.is_empty d || String.equal d sandbox then None else Some d in
  match Oasis_thread.get state.threads id with
  | Some th when not (String.is_empty th.Oasis_thread.worktree_path) -> Some th.Oasis_thread.worktree_path
  | Some th -> (
      match explicit th.Oasis_thread.workdir with
      | Some d -> Some d
      | None -> None)
  | None ->
      List.find (ConcurrentHashMap.values state.feed) ~fn:(fun t ->
        String.equal t.Oasis_feed.workspace id && Option.is_some (explicit t.Oasis_feed.workdir))
      |> Option.and_then ~fn:(fun t -> explicit t.Oasis_feed.workdir)

(** GET /api/workspace?id=: the files a task's agents produced. *)
let handle_workspace = fun (state : state) (ctx : Trail.ctx) ->
  let config = Sync.Atomic.get state.config in
  match query_param ctx "id" with
  | Some id -> (
      match recorded_workdir state ~id with
      | Some dir when Oasis_agent.is_dir dir -> Trail.json ctx (Oasis_workspace.listing_at ~id ~dir)
      | _ when Oasis_workspace.exists config ~id -> Trail.json ctx (Oasis_workspace.listing_json config ~id)
      | _ -> Trail.json ~status:Net.Http.Status.NotFound ctx (Json.obj [ ("error", Json.string "这个任务没有工作目录") ]))
  | None -> Trail.json ~status:Net.Http.Status.NotFound ctx (Json.obj [ ("error", Json.string "这个任务没有工作目录") ])

(** GET /api/workspace/file?id=&path=: one produced file (text, capped). *)
let handle_workspace_file = fun (state : state) (ctx : Trail.ctx) ->
  let config = Sync.Atomic.get state.config in
  match (query_param ctx "id", query_param ctx "path") with
  | (Some id, Some path) -> (
      let read =
        match recorded_workdir state ~id with
        | Some dir -> Oasis_workspace.read_under ~base:dir ~id ~path
        | None -> Oasis_workspace.read_file config ~id ~path
      in
      match read with
      | Ok j -> Trail.json ctx j
      | Error e -> Trail.json ~status:Net.Http.Status.NotFound ctx (Json.obj [ ("error", Json.string e) ]))
  | _ -> Trail.json ~status:Net.Http.Status.BadRequest ctx (Json.obj [ ("error", Json.string "缺少 id 或 path") ])

(** GET /api/workspace/git?thread=: the repository, worktree, branch and
    baseline commit recorded for a conversation. *)
let handle_workspace_git = fun (state : state) (ctx : Trail.ctx) ->
  match query_param ctx "thread" |> Option.and_then ~fn:(Oasis_thread.get state.threads) with
  | None -> Trail.json ~status:Net.Http.Status.NotFound ctx (Json.obj [ ("error", Json.string "没有这个对话") ])
  | Some th ->
      Trail.json ctx
        (Json.obj
          [
            ("thread", Json.string th.Oasis_thread.id);
            ("source_repo", Json.string th.Oasis_thread.source_repo);
            ("worktree", Json.string th.Oasis_thread.worktree_path);
            ("branch", Json.string th.Oasis_thread.branch);
            ("base_ref", Json.string th.Oasis_thread.base_ref);
            ("is_git", Json.bool (not (String.is_empty th.Oasis_thread.worktree_path)));
          ])

(** GET /api/workspace/diff?thread=: unified diff from the recorded base
    commit, plus porcelain status with untracked files listed separately. *)
let handle_workspace_diff = fun (state : state) (ctx : Trail.ctx) ->
  match query_param ctx "thread" |> Option.and_then ~fn:(Oasis_thread.get state.threads) with
  | None -> Trail.json ~status:Net.Http.Status.NotFound ctx (Json.obj [ ("error", Json.string "没有这个对话") ])
  | Some th when String.is_empty th.Oasis_thread.worktree_path ->
      Trail.json ~status:Net.Http.Status.NotFound ctx (Json.obj [ ("error", Json.string "这个对话没有绑定 git worktree") ])
  | Some th -> (
      match
        Oasis_git.diff
          ~ignore:th.Oasis_thread.repo_rules.Oasis_repo.rp_review_ignore
          ~worktree_path:th.Oasis_thread.worktree_path
          ~base_ref:th.Oasis_thread.base_ref
      with
      | Error e -> Trail.json ~status:Net.Http.Status.BadRequest ctx (Json.obj [ ("error", Json.string e) ])
      | Ok d ->
          Trail.json ctx
            (Json.obj
              [
                ("thread", Json.string th.Oasis_thread.id);
                ("source_repo", Json.string th.Oasis_thread.source_repo);
                ("worktree", Json.string th.Oasis_thread.worktree_path);
                ("branch", Json.string th.Oasis_thread.branch);
                ("base_ref", Json.string th.Oasis_thread.base_ref);
                ("diff", Json.string d.Oasis_git.diff);
                ("status", Json.string d.Oasis_git.status);
                ("untracked", Json.array (List.map d.Oasis_git.untracked ~fn:Json.string));
                ("truncated", Json.bool d.Oasis_git.truncated);
              ]))

(** GET /api/workspace/repo?thread=: the repository rules read from the base
    commit, the setup state, and whether hooks run automatically. *)
let handle_workspace_repo = fun (state : state) (ctx : Trail.ctx) ->
  let config = Sync.Atomic.get state.config in
  match query_param ctx "thread" |> Option.and_then ~fn:(Oasis_thread.get state.threads) with
  | None -> Trail.json ~status:Net.Http.Status.NotFound ctx (Json.obj [ ("error", Json.string "没有这个对话") ])
  | Some th ->
      Trail.json ctx
        (Json.obj
          [
            ("thread", Json.string th.Oasis_thread.id);
            ("source_repo", Json.string th.Oasis_thread.source_repo);
            ("worktree", Json.string th.Oasis_thread.worktree_path);
            ("branch", Json.string th.Oasis_thread.branch);
            ("base_ref", Json.string th.Oasis_thread.base_ref);
            ("repo_commit", Json.string th.Oasis_thread.repo_commit);
            ("rules", Oasis_repo.to_json th.Oasis_thread.repo_rules);
            ("setup_status", Json.string th.Oasis_thread.setup_status);
            ("setup_output", Json.string th.Oasis_thread.setup_output);
            ("setup_finished_ms", Json.int th.Oasis_thread.setup_finished_ms);
            ("run_repo_hooks", Json.bool config.Oasis_config.run_repo_hooks);
          ])

(** POST /api/workspace/setup {"thread": id}: runs the repository's setup
    commands now. This is the manual path used when [run_repo_hooks] is off
    (the default). Refuses while an agent turn or another setup is running. *)
let handle_workspace_setup = fun (state : state) (ctx : Trail.ctx) ->
  let body = parse_json_body ctx in
  let thread_id =
    Json.get_field "thread" body |> Option.and_then ~fn:Json.get_string
    |> Option.unwrap_or ~default:""
  in
  match Oasis_thread.get state.threads thread_id with
  | None ->
      Trail.json ~status:Net.Http.Status.NotFound ctx
        (Json.obj [ ("error", Json.string "没有这个对话") ])
  | Some th when String.is_empty th.Oasis_thread.worktree_path ->
      Trail.json ~status:Net.Http.Status.BadRequest ctx
        (Json.obj [ ("error", Json.string "这个对话没有绑定 git worktree") ])
  | Some th when not (Oasis_agent.is_dir th.Oasis_thread.worktree_path) ->
      Trail.json ~status:Net.Http.Status.BadRequest ctx
        (Json.obj [ ("error", Json.string ("worktree 不存在：" ^ th.Oasis_thread.worktree_path)) ])
  | Some th when List.is_empty th.Oasis_thread.repo_rules.Oasis_repo.rp_setup ->
      Trail.json ~status:Net.Http.Status.BadRequest ctx
        (Json.obj [ ("error", Json.string "这个仓库的 oasis.yaml 没有 setup 命令") ])
  | Some th when Oasis_thread.has_running_turn th ->
      Trail.json ~status:Net.Http.Status.Conflict ctx
        (Json.obj [ ("error", Json.string "当前轮还在跑，等它结束再运行 setup") ])
  | Some th when String.equal th.Oasis_thread.setup_status "running" ->
      Trail.json ~status:Net.Http.Status.Conflict ctx
        (Json.obj [ ("error", Json.string "setup 已经在运行") ])
  | Some th ->
      Oasis_thread.begin_setup state.threads ~id:thread_id;
      Oasis_thread.save state.threads ~path:(threads_file state);
      let result =
        Oasis_hook.run ~cwd:th.Oasis_thread.worktree_path
          ~commands:th.Oasis_thread.repo_rules.Oasis_repo.rp_setup
          ~env:th.Oasis_thread.repo_rules.Oasis_repo.rp_env
          ~passthrough:th.Oasis_thread.repo_rules.Oasis_repo.rp_env_passthrough
          ~timeout_s:300
      in
      Oasis_thread.finish_setup state.threads ~id:thread_id
        ~status:(if result.Oasis_hook.hr_ok then "ok" else "failed")
        ~output:result.Oasis_hook.hr_output;
      Oasis_thread.save state.threads ~path:(threads_file state);
      broadcast_event state ~type_:"repo_setup" ~request_id:""
        ~data:
          (Json.obj
            [
              ("thread", Json.string thread_id);
              ("status", Json.string (if result.Oasis_hook.hr_ok then "ok" else "failed"));
              ("ok", Json.bool result.Oasis_hook.hr_ok);
            ]);
      Trail.json ctx
        (Json.obj
          [
            ("ok", Json.bool result.Oasis_hook.hr_ok);
            ("thread", Json.string thread_id);
            ("status", Json.string (if result.Oasis_hook.hr_ok then "ok" else "failed"));
            ("output", Json.string result.Oasis_hook.hr_output);
            ("truncated", Json.bool result.Oasis_hook.hr_truncated);
            ("timed_out", Json.bool result.Oasis_hook.hr_timed_out);
            ("exit_code", Json.int result.Oasis_hook.hr_exit_code);
            ("failed_command", Json.string result.Oasis_hook.hr_failed_command);
          ])

(** GET /api/thread/race?thread=&race=: the race comparisons recorded on a
    conversation. Without [race] every race is returned, oldest first. *)
let handle_thread_race = fun (state : state) (ctx : Trail.ctx) ->
  match query_param ctx "thread" |> Option.and_then ~fn:(Oasis_thread.get state.threads) with
  | None -> Trail.json ~status:Net.Http.Status.NotFound ctx (Json.obj [ ("error", Json.string "没有这个对话") ])
  | Some th ->
      let races =
        match query_param ctx "race" with
        | Some race_id -> (
            match Oasis_thread.find_race th ~race_id with
            | Some r -> [ r ]
            | None -> [])
        | None -> th.Oasis_thread.races
      in
      Trail.json ctx
        (Json.obj
          [
            ("thread", Json.string th.Oasis_thread.id);
            ("source_repo", Json.string th.Oasis_thread.source_repo);
            ("races", Json.array (List.map races ~fn:Oasis_thread.race_json));
          ])

(** GET /api/thread/race/diff?thread=&race=&seat=: the unified diff of one
    race seat, generated from its own worktree and the shared base commit. *)
let handle_thread_race_diff = fun (state : state) (ctx : Trail.ctx) ->
  match (query_param ctx "thread", query_param ctx "race", query_param ctx "seat") with
  | (Some thread_id, Some race_id, Some seat_name) -> (
      match Oasis_thread.get state.threads thread_id with
      | None -> Trail.json ~status:Net.Http.Status.NotFound ctx (Json.obj [ ("error", Json.string "没有这个对话") ])
      | Some th -> (
          match Oasis_thread.find_race th ~race_id with
          | None -> Trail.json ~status:Net.Http.Status.NotFound ctx (Json.obj [ ("error", Json.string "没有这个 race") ])
          | Some r -> (
              match
                List.find r.Oasis_thread.seats ~fn:(fun s ->
                  String.equal s.Oasis_thread.seat_name seat_name)
              with
              | None -> Trail.json ~status:Net.Http.Status.NotFound ctx (Json.obj [ ("error", Json.string "没有这个席位") ])
              | Some s when String.is_empty s.Oasis_thread.worktree_path ->
                  Trail.json ~status:Net.Http.Status.BadRequest ctx
                    (Json.obj [ ("error", Json.string "这个席位没有 worktree") ])
              | Some s -> (
                  match
                    Oasis_git.diff
                      ~ignore:th.Oasis_thread.repo_rules.Oasis_repo.rp_review_ignore
                      ~worktree_path:s.Oasis_thread.worktree_path
                      ~base_ref:s.Oasis_thread.base_ref
                  with
                  | Error e -> Trail.json ~status:Net.Http.Status.BadRequest ctx (Json.obj [ ("error", Json.string e) ])
                  | Ok d ->
                      Trail.json ctx
                        (Json.obj
                          [
                            ("thread", Json.string thread_id);
                            ("race", Json.string race_id);
                            ("seat", Json.string s.Oasis_thread.seat_name);
                            ("worktree", Json.string s.Oasis_thread.worktree_path);
                            ("branch", Json.string s.Oasis_thread.branch);
                            ("base_ref", Json.string s.Oasis_thread.base_ref);
                            ("status", Json.string s.Oasis_thread.status);
                            ("error", Json.string s.Oasis_thread.error);
                            ("diff", Json.string d.Oasis_git.diff);
                            ("status_text", Json.string d.Oasis_git.status);
                            ("untracked", Json.array (List.map d.Oasis_git.untracked ~fn:Json.string));
                            ("truncated", Json.bool d.Oasis_git.truncated);
                          ])))))
  | _ ->
      Trail.json ~status:Net.Http.Status.BadRequest ctx
        (Json.obj [ ("error", Json.string "缺少 thread、race 或 seat") ])

(** GET /api/thread/review?thread=: line comments stored on the thread. *)
let handle_list_reviews = fun (state : state) (ctx : Trail.ctx) ->
  match query_param ctx "thread" |> Option.and_then ~fn:(Oasis_thread.get state.threads) with
  | None -> Trail.json ~status:Net.Http.Status.NotFound ctx (Json.obj [ ("error", Json.string "没有这个对话") ])
  | Some th -> Trail.json ctx (Json.obj [ ("thread", Json.string th.Oasis_thread.id); ("reviews", Oasis_thread.reviews_json th) ])

let review_path_ok = fun path ->
  if String.is_empty path || String.starts_with ~prefix:"/" path then false
  else
    let segments = String.split ~by:"/" path in
    not (List.any segments ~fn:(fun s -> String.is_empty s || String.equal s ".."))

let review_prompt = fun ?(instructions = "") comments ->
  let lines =
    List.map comments ~fn:(fun (path, line, side, body) ->
      "- " ^ path ^ ":" ^ Int.to_string line ^ " (" ^ side ^ "): " ^ body)
  in
  let extra =
    if String.is_empty (String.trim instructions) then ""
    else "\n\n[仓库评审约定]\n" ^ instructions
  in
  "[Oasis] 请按下面的行级评审意见修改当前 worktree。不要自动 commit，不要 push，不要开 PR。"
  ^ "改完后简要说明改了哪些文件和为什么。" ^ extra ^ "\n\n" ^ String.concat "\n" lines

let transcript_of = fun (th : Oasis_thread.thread) ->
  Oasis_thread.history th ~max_chars:30000
  |> List.map ~fn:(fun (x : Oasis_thread.turn) ->
    "user: " ^ x.Oasis_thread.prompt ^ "\nassistant: " ^ x.Oasis_thread.answer)
  |> String.concat "\n\n"

(** POST /api/thread/review {"thread", "comments": [{path,line,side,body}]}:
    stores the comments and starts the next turn with the previous agent, in
    the same worktree and CLI session. Rejected while a turn is running. *)
let handle_post_review = fun (state : state) (ctx : Trail.ctx) ->
  let body = parse_json_body ctx in
  let thread_id =
    Json.get_field "thread" body |> Option.and_then ~fn:Json.get_string
    |> Option.unwrap_or ~default:""
  in
  match Oasis_thread.get state.threads thread_id with
  | None -> Trail.json ~status:Net.Http.Status.NotFound ctx (Json.obj [ ("error", Json.string "没有这个对话") ])
  | Some th when Oasis_thread.has_running_turn th ->
      Trail.json ~status:Net.Http.Status.Conflict ctx
        (Json.obj [ ("error", Json.string "当前轮还在跑，等它结束再提交评审") ])
  | Some th when String.is_empty th.Oasis_thread.worktree_path ->
      Trail.json ~status:Net.Http.Status.BadRequest ctx
        (Json.obj [ ("error", Json.string "这个对话没有绑定 git worktree") ])
  | Some th when not (Oasis_agent.is_dir th.Oasis_thread.worktree_path) ->
      Trail.json ~status:Net.Http.Status.BadRequest ctx
        (Json.obj [ ("error", Json.string ("worktree 不存在：" ^ th.Oasis_thread.worktree_path)) ])
  | Some th -> (
      let comments_json =
        Json.get_field "comments" body |> Option.and_then ~fn:Json.get_array
        |> Option.unwrap_or ~default:[]
      in
      let parsed =
        List.map comments_json ~fn:(fun j ->
          let path =
            Json.get_field "path" j |> Option.and_then ~fn:Json.get_string
            |> Option.map ~fn:String.trim |> Option.unwrap_or ~default:""
          in
          let line =
            Json.get_field "line" j |> Option.and_then ~fn:Json.get_int
            |> Option.unwrap_or ~default:0
          in
          let side =
            Json.get_field "side" j |> Option.and_then ~fn:Json.get_string
            |> Option.map ~fn:String.trim |> Option.unwrap_or ~default:"new"
          in
          let body =
            Json.get_field "body" j |> Option.and_then ~fn:Json.get_string
            |> Option.map ~fn:String.trim |> Option.unwrap_or ~default:""
          in
          if not (review_path_ok path) then Error ("bad path: " ^ path)
          else if line <= 0 then Error ("bad line: " ^ Int.to_string line)
          else if not (String.equal side "new" || String.equal side "old") then Error ("bad side: " ^ side)
          else if String.is_empty body then Error "empty comment body"
          else Ok (path, line, side, Oasis_steps.clip body 4000))
      in
      let errors = List.filter_map parsed ~fn:(function Error e -> Some e | Ok _ -> None) in
      let comments = List.filter_map parsed ~fn:(function Ok c -> Some c | Error _ -> None) in
      if not (List.is_empty errors) then
        Trail.json ~status:Net.Http.Status.BadRequest ctx
          (Json.obj [ ("error", Json.string (String.concat "; " errors)) ])
      else if List.is_empty comments then
        Trail.json ~status:Net.Http.Status.BadRequest ctx
          (Json.obj [ ("error", Json.string "至少一条行级评论") ])
      else if List.length comments > 100 then
        Trail.json ~status:Net.Http.Status.BadRequest ctx
          (Json.obj [ ("error", Json.string "一次最多 100 条评论") ])
      else
        match Oasis_thread.last_turn th with
        | None -> Trail.json ~status:Net.Http.Status.BadRequest ctx (Json.obj [ ("error", Json.string "这个对话还没有执行过") ])
        | Some last when String.is_empty last.Oasis_thread.executor ->
            Trail.json ~status:Net.Http.Status.BadRequest ctx (Json.obj [ ("error", Json.string "上一轮没有执行者") ])
        | Some last -> (
            let config = Sync.Atomic.get state.config in
            match find_agent config last.Oasis_thread.executor with
            | None ->
                Trail.json ~status:Net.Http.Status.BadRequest ctx
                  (Json.obj [ ("error", Json.string ("找不到上一轮的 agent：" ^ last.Oasis_thread.executor)) ])
            | Some agent ->
                Oasis_thread.add_reviews state.threads ~id:thread_id comments;
                Oasis_thread.save state.threads ~path:(threads_file state);
                let stored = Oasis_thread.get state.threads thread_id in
                let reviews_json =
                  match stored with Some x -> Oasis_thread.reviews_json x | None -> Json.array []
                in
                let session = Oasis_thread.session_of th ~agent:last.Oasis_thread.executor in
                let resumed =
                  match session with
                  | Some sid -> Oasis_agent.with_resume agent ~session:sid
                  | None -> None
                in
                let agent =
                  match resumed with Some a -> a | None -> agent
                in
                let prompt =
                  let base =
                    review_prompt
                      ~instructions:th.Oasis_thread.repo_rules.Oasis_repo.rp_review_instructions
                      comments
                  in
                  match resumed with
                  | Some _ -> base
                  | None -> base ^ "\n\n[之前的对话]\n" ^ transcript_of th
                in
                let agent = { agent with Oasis_agent.workdir = th.Oasis_thread.worktree_path } in
                let request_id = new_request_id () in
                let title = Oasis_feed.title_of_text (review_prompt comments) in
                broadcast_event state ~type_:"task_started" ~request_id
                  ~data:
                    (Json.obj
                      [
                        ("category", Json.string "coding");
                        ("goal", Json.string config.Oasis_config.policy.Oasis_config.goal);
                        ("title", Json.string title);
                        ("prompt", Json.string (Oasis_steps.clip prompt 8000));
                        ("thread", Json.string thread_id);
                        ("turn", Json.int (List.length th.Oasis_thread.turns + 1));
                        ("source", Json.string "review");
                        ("mode", Json.string "agent");
                        ("stream", Json.bool false);
                      ]);
                let model =
                  match List.head agent.Oasis_agent.models with
                  | Some m -> m
                  | None -> ""
                in
                let _ =
                  spawn (fun () ->
                    watch_task state ~request_id ();
                    let _ =
                      Oasis_signals.update state.signals agent.Oasis_agent.name
                        ~fn:Oasis_signals.mark_in_flight
                    in
                    emit_attempt_started state ~request_id ~account:agent.Oasis_agent.name;
                    let t0 = Time.Instant.now () in
                    let watch_session = session_watch state ~request_id in
                    let observe =
                      agent_step_observer state ~request_id
                        ~agent:agent.Oasis_agent.name
                        ~command:agent.Oasis_agent.command
                    in
                    let on_line line =
                      watch_session ~agent:agent.Oasis_agent.name line;
                      observe line
                    in
                    let result =
                      try blocking_agent_call ~on_line ~agent ~model ~prompt
                      with _ -> Error "agent review turn crashed"
                    in
                    let latency_ms = Time.Duration.to_millis (Time.Instant.elapsed t0) in
                    let _ =
                      Oasis_signals.update state.signals agent.Oasis_agent.name
                        ~fn:(fun s -> Oasis_signals.release_in_flight s)
                    in
                    (match result with
                     | Ok text ->
                         let _ =
                           Oasis_signals.update state.signals agent.Oasis_agent.name
                             ~fn:(fun s ->
                               Oasis_signals.record_success s ~latency_ms
                                 ~tokens:(String.length text / 4)
                                 (Oasis_signals.now_ms ()))
                         in
                         emit_attempt_finished state ~request_id
                           ~account:agent.Oasis_agent.name ~status:(Some 200)
                           ~latency_ms ~error:None;
                         emit_task_done ~answer:text state ~request_id
                           ~chosen:(Some agent.Oasis_agent.name) ~attempts:1 ~ok:true
                     | Error err ->
                         let _ =
                           Oasis_signals.update state.signals agent.Oasis_agent.name
                             ~fn:(fun s ->
                               Oasis_signals.record_failure s ~error:err
                                 (Oasis_signals.now_ms ()))
                         in
                         emit_attempt_finished state ~request_id
                           ~account:agent.Oasis_agent.name ~status:None
                           ~latency_ms ~error:(Some err);
                         let cancelled =
                           Option.is_some (cancel_reason_of err)
                         in
                         emit_task_done ~cancelled ~error:err state ~request_id
                           ~chosen:None ~attempts:1 ~ok:false);
                    unwatch_task state ~request_id;
                    Ok ())
                in
                Trail.json ~status:Net.Http.Status.Accepted ctx
                  (Json.obj
                    [
                      ("ok", Json.bool true);
                      ("thread", Json.string thread_id);
                      ("request_id", Json.string request_id);
                      ("agent", Json.string agent.Oasis_agent.name);
                      ("worktree", Json.string th.Oasis_thread.worktree_path);
                      ("branch", Json.string th.Oasis_thread.branch);
                      ("reviews", reviews_json);
                    ])))

(** POST /api/thread/review/resolve {"thread", "ids": [...]}: mark comments
    as handled after a revision. *)
let handle_resolve_reviews = fun (state : state) (ctx : Trail.ctx) ->
  let body = parse_json_body ctx in
  let thread_id =
    Json.get_field "thread" body |> Option.and_then ~fn:Json.get_string
    |> Option.unwrap_or ~default:""
  in
  let ids =
    Json.get_field "ids" body |> Option.and_then ~fn:Json.get_array
    |> Option.unwrap_or ~default:[]
    |> List.filter_map ~fn:Json.get_string
  in
  match Oasis_thread.get state.threads thread_id with
  | None -> Trail.json ~status:Net.Http.Status.NotFound ctx (Json.obj [ ("error", Json.string "没有这个对话") ])
  | Some _ ->
      Oasis_thread.resolve_reviews state.threads ~id:thread_id ~review_ids:ids;
      Oasis_thread.save state.threads ~path:(threads_file state);
      let th = Oasis_thread.get state.threads thread_id in
      Trail.json ctx
        (Json.obj
          [
            ("ok", Json.bool true);
            ("thread", Json.string thread_id);
            ("reviews", match th with Some x -> Oasis_thread.reviews_json x | None -> Json.array []);
          ])

(** GET /api/health: cheap liveness and queue depth for the dashboard, the
    iOS app and deploy checks. It does not scan session files or call an
    upstream; all counts come from the in-memory thread table. *)
let handle_health = fun (state : state) (ctx : Trail.ctx) ->
  let threads = ConcurrentHashMap.values state.threads in
  let count_state = fun name ->
    List.length
      (List.filter threads ~fn:(fun th ->
           String.equal (Oasis_thread.state_of th) name))
  in
  let sum = fun f ->
    List.fold_left threads ~init:0 ~fn:(fun n th -> n + f th)
  in
  let open_gates = sum (fun th -> List.length (Oasis_thread.open_gates th)) in
  let open_approvals =
    sum (fun th -> List.length (Oasis_thread.open_approvals th))
  in
  let queued = sum Oasis_thread.queue_len in
  let worktrees =
    List.length
      (List.filter threads ~fn:(fun th ->
           not (String.is_empty th.Oasis_thread.worktree_path)))
  in
  let uptime_s = max 0 ((Oasis_signals.now_ms () - state.started_ms) / 1000) in
  Trail.json ctx
    (Json.obj
      [
        ("ok", Json.bool true);
        ("version", Json.string "0.2");
        ("commit", Json.string state.build_commit);
        ("started_ms", Json.int state.started_ms);
        ("uptime_s", Json.int uptime_s);
        ("threads", Json.int (List.length threads));
        ("running", Json.int (count_state "running"));
        ("waiting_input", Json.int (count_state "waiting_input"));
        ("waiting_approval", Json.int (count_state "waiting_approval"));
        ("queued", Json.int (count_state "queued"));
        ("done", Json.int (count_state "done"));
        ("failed", Json.int (count_state "failed"));
        ("cancelled", Json.int (count_state "cancelled"));
        ("interrupted", Json.int (count_state "interrupted"));
        ("idle", Json.int (count_state "idle"));
        ("queue", Json.int queued);
        ("gates", Json.int open_gates);
        ("approvals", Json.int open_approvals);
        ("needs", Json.int (open_gates + open_approvals));
        ("worktrees", Json.int worktrees);
      ])

(** GET /api/needs: open gates and pending approvals across all threads,
    newest first. This is the dashboard / iOS "Needs You" feed; queued
    messages are reported alongside so the user knows work is waiting too.

    iOS polls this without any app-side schema work: every item carries both
    the nested [gate]/[approval] objects and flat [kind]/[id]/[agent]/
    [question]/[options]/[tool]/[summary]/[expires_ms] fields. [limit] and
    [thread] narrow the feed, and [If-None-Match] returns 304 when nothing
    changed, so a once-every-few-seconds poll stays cheap. *)
let handle_needs = fun (state : state) (ctx : Trail.ctx) ->
  let limit =
    query_param ctx "limit" |> Option.and_then ~fn:Int.from_string_opt
    |> Option.unwrap_or ~default:50 |> max 1 |> min 200
  in
  let thread_filter = query_param ctx "thread" in
  let all =
    ConcurrentHashMap.values state.threads
    |> List.filter ~fn:(fun th ->
           (Oasis_thread.has_open_gate th || Oasis_thread.has_open_approval th)
           &&
           match thread_filter with
           | Some id -> String.equal th.Oasis_thread.id id
           | None -> true)
    |> List.sort ~compare:(fun a b ->
           Int.compare b.Oasis_thread.updated_ms a.Oasis_thread.updated_ms)
  in
  let latest =
    List.fold_left all ~init:0 ~fn:(fun acc th ->
        max acc th.Oasis_thread.updated_ms)
  in
  let etag =
    "\"needs-" ^ Int.to_string (List.length all) ^ "-" ^ Int.to_string latest ^ "\""
  in
  let not_modified =
    match Net.Http.Request.get_header ctx.req "if-none-match" with
    | Some tag -> String.equal (String.trim tag) etag
    | None -> false
  in
  if not_modified then
    Trail.send_resp ctx
      (Net.Http.Response.create (Net.Http.Status.from_int 304)
      |> fun r -> Net.Http.Response.with_header r "ETag" etag
      |> fun r -> Net.Http.Response.with_header r "Cache-Control" "no-cache")
  else
    let items =
      List.take all ~len:limit
      |> List.map ~fn:(fun th ->
             let gate_opt =
               match Oasis_thread.open_gates th with
               | g :: _ -> Some g
               | [] -> None
             in
             let approval_opt = Oasis_thread.pending_approval th in
             let gate_id =
               match gate_opt with Some g -> g.Oasis_thread.gate_id | None -> ""
             in
             let approval_id =
               match approval_opt with
               | Some a -> a.Oasis_thread.approval_id
               | None -> ""
             in
             let kind =
               match approval_opt, gate_opt with
               | Some _, _ -> "approval"
               | None, Some _ -> "gate"
               | None, None -> ""
             in
             let agent =
               match approval_opt, gate_opt with
               | Some a, _ -> a.Oasis_thread.agent
               | None, Some g -> g.Oasis_thread.asked_by
               | None, None -> ""
             in
             let question =
               match gate_opt with Some g -> g.Oasis_thread.question | None -> ""
             in
             let options =
               match gate_opt with
               | Some g -> Json.array (List.map g.Oasis_thread.options ~fn:Json.string)
               | None -> Json.array []
             in
             let tool =
               match approval_opt with Some a -> a.Oasis_thread.tool | None -> ""
             in
             let summary =
               match approval_opt with Some a -> a.Oasis_thread.summary | None -> ""
             in
             let expires_ms =
               match approval_opt with Some a -> a.Oasis_thread.expires_ms | None -> 0
             in
             let created_ms =
               match approval_opt, gate_opt with
               | Some a, _ -> a.Oasis_thread.created_ms
               | None, Some g -> g.Oasis_thread.created_ms
               | None, None -> th.Oasis_thread.updated_ms
             in
             let gate =
               match gate_opt with
               | Some g -> Oasis_thread.gate_json g
               | None -> Json.null
             in
             let approval =
               match approval_opt with
               | Some a -> Oasis_thread.approval_json a
               | None -> Json.null
             in
             Json.obj
               [
                 ("thread", Json.string th.Oasis_thread.id);
                 ("title", Json.string th.Oasis_thread.title);
                 ("state", Json.string (Oasis_thread.state_of th));
                 ("updated_ms", Json.int th.Oasis_thread.updated_ms);
                 ("queued", Json.int (Oasis_thread.queue_len th));
                 ("gate", gate);
                 ("approval", approval);
                 ("kind", Json.string kind);
                 ("id", Json.string (if String.is_empty approval_id then gate_id else approval_id));
                 ("gate_id", Json.string gate_id);
                 ("approval_id", Json.string approval_id);
                 ("agent", Json.string agent);
                 ("question", Json.string question);
                 ("options", options);
                 ("tool", Json.string tool);
                 ("summary", Json.string summary);
                 ("expires_ms", Json.int expires_ms);
                 ("created_ms", Json.int created_ms);
               ])
    in
    Trail.put_resp_header ctx ~name:"ETag" ~value:etag
    |> fun ctx -> Trail.put_resp_header ctx ~name:"Cache-Control" ~value:"no-cache"
    |> fun ctx ->
    Trail.json ctx
      (Json.obj
        [
          ("count", Json.int (List.length all));
          ("items", Json.array items);
        ])

(** GET /api/notify: configured channels and the last delivery result.
    URLs and tokens are deliberately not echoed. *)
let handle_notify_status = fun (state : state) (ctx : Trail.ctx) ->
  let config = Sync.Atomic.get state.config in
  Trail.json ctx (Oasis_notify.status_json ~config)

(** POST /api/notify/test: send one test notification through every
    configured channel. Delivery is asynchronous; poll GET /api/notify. *)
let handle_notify_test = fun (state : state) (ctx : Trail.ctx) ->
  let config = Sync.Atomic.get state.config in
  Oasis_notify.test ~config;
  Trail.json ctx
    (Json.obj
      [
        ("ok", Json.bool true);
        ("notify", Oasis_notify.status_json ~config);
      ])

(** POST /api/gate/answer {"thread", "gate", "answer"}: first answer wins.
    A live turn gets the answer in its inbox; a finished turn is resumed on
    the same thread, worktree and CLI session. *)
let handle_gate_answer = fun (state : state) (ctx : Trail.ctx) ->
  let body = parse_json_body ctx in
  let str k =
    Json.get_field k body |> Option.and_then ~fn:Json.get_string
    |> Option.map ~fn:String.trim |> Option.unwrap_or ~default:""
  in
  let thread_id = str "thread" and gate_id = str "gate" in
  let answer = str "answer" in
  if String.is_empty thread_id || String.is_empty gate_id then
    Trail.json ~status:Net.Http.Status.BadRequest ctx
      (Json.obj [ ("error", Json.string "缺少 thread 或 gate") ])
  else if String.is_empty answer then
    Trail.json ~status:Net.Http.Status.BadRequest ctx
      (Json.obj [ ("error", Json.string "回答不能为空") ])
  else
    match Oasis_thread.get state.threads thread_id with
    | None ->
        Trail.json ~status:Net.Http.Status.NotFound ctx
          (Json.obj [ ("error", Json.string "没有这个对话") ])
    | Some _ -> (
        match
          Oasis_thread.answer_gate state.threads ~id:thread_id ~gate_id
            ~answer:(Oasis_steps.clip answer 8000)
        with
        | Oasis_thread.Gate_missing ->
            Trail.json ~status:Net.Http.Status.NotFound ctx
              (Json.obj [ ("error", Json.string "没有这个 gate") ])
        | Oasis_thread.Gate_already_answered g ->
            let msg =
              if String.equal g.Oasis_thread.status "cancelled" then
                "这个问题已经被忽略"
              else "这个问题已经回答过，首个回答生效"
            in
            Trail.json ~status:Net.Http.Status.Conflict ctx
              (Json.obj
                [
                  ("error", Json.string msg);
                  ("status", Json.string g.Oasis_thread.status);
                  ("answer", Json.string g.Oasis_thread.answer);
                  ("answered_ms", Json.int g.Oasis_thread.answered_ms);
                ])
        | Oasis_thread.Gate_answered g ->
            Oasis_thread.save state.threads ~path:(threads_file state);
            let running =
              Oasis_thread.get state.threads thread_id
              |> Option.map ~fn:Oasis_thread.has_running_turn
              |> Option.unwrap_or ~default:false
            in
            let delivered =
              if running && not (String.is_empty g.Oasis_thread.asked_by) then
                match
                  Oasis_inbox.deliver state.inbox ~from:"user"
                    ~to_agent:g.Oasis_thread.asked_by
                    ~text:("[Oasis gate " ^ gate_id ^ "] 用户回答：\n" ^ answer)
                with
                | Ok _ -> true
                | Error _ -> false
              else false
            in
            broadcast_event state ~type_:"gate_answered"
              ~request_id:g.Oasis_thread.request_id
              ~data:
                (Json.obj
                  [
                    ("thread", Json.string thread_id);
                    ("gate", Oasis_thread.gate_json g);
                    ("delivered", Json.bool delivered);
                    ("running", Json.bool running);
                  ]);
            if running then
              Trail.json ~status:(Net.Http.Status.from_int 202) ctx
                (Json.obj
                  [
                    ("ok", Json.bool true);
                    ("thread", Json.string thread_id);
                    ("gate", Json.string gate_id);
                    ("resumed", Json.bool false);
                    ("delivered", Json.bool delivered);
                    (
                      "message",
                      Json.string
                        "已回答。当前轮还在跑，回答已送进 agent 的收件箱；如果它没读到，这一轮结束后 Oasis 会接着这个会话继续。"
                    );
                  ])
            else (
              Oasis_queue.resume_gate state ~thread_id ~gate_id;
              Trail.json ~status:(Net.Http.Status.from_int 202) ctx
                (Json.obj
                  [
                    ("ok", Json.bool true);
                    ("thread", Json.string thread_id);
                    ("gate", Json.string gate_id);
                    ("resumed", Json.bool true);
                    ("delivered", Json.bool false);
                    ("agent", Json.string g.Oasis_thread.asked_by);
                    (
                      "message",
                      Json.string
                        "已回答。这个对话会在同一个 worktree 和 CLI 会话里继续。"
                    );
                  ])))

(** POST /api/gate/cancel {"thread", "gate"}: dismisses a question without
    answering it. *)
let handle_gate_cancel = fun (state : state) (ctx : Trail.ctx) ->
  let body = parse_json_body ctx in
  let str k =
    Json.get_field k body |> Option.and_then ~fn:Json.get_string
    |> Option.unwrap_or ~default:""
  in
  let thread_id = str "thread" and gate_id = str "gate" in
  match Oasis_thread.get state.threads thread_id with
  | None ->
      Trail.json ~status:Net.Http.Status.NotFound ctx
        (Json.obj [ ("error", Json.string "没有这个对话") ])
  | Some _ ->
      let ok =
        Oasis_thread.cancel_gate state.threads ~id:thread_id ~gate_id
      in
      if not ok then
        Trail.json ~status:Net.Http.Status.NotFound ctx
          (Json.obj [ ("error", Json.string "没有这个 gate，或它已经回答/取消") ])
      else (
        Oasis_thread.save state.threads ~path:(threads_file state);
        broadcast_event state ~type_:"gate_cancelled" ~request_id:""
          ~data:
            (Json.obj
              [
                ("thread", Json.string thread_id);
                ("gate", Json.string gate_id);
              ]);
        Trail.json ctx
          (Json.obj [ ("ok", Json.bool true); ("thread", Json.string thread_id) ]))

(** POST /api/approval/decide {"thread", "approval", "decision": "allow" |
    "deny", "reason"}: first decision wins. The blocked MCP call sees it
    within one poll interval and returns allow/deny to Claude. *)
let handle_approval_decide = fun (state : state) (ctx : Trail.ctx) ->
  let body = parse_json_body ctx in
  let str k =
    Json.get_field k body |> Option.and_then ~fn:Json.get_string
    |> Option.map ~fn:String.trim |> Option.unwrap_or ~default:""
  in
  let thread_id = str "thread" and approval_id = str "approval" in
  let decision = String.lowercase_ascii (str "decision") in
  let reason = str "reason" in
  if String.is_empty thread_id || String.is_empty approval_id then
    Trail.json ~status:Net.Http.Status.BadRequest ctx
      (Json.obj [ ("error", Json.string "缺少 thread 或 approval") ])
  else if not (String.equal decision "allow" || String.equal decision "deny") then
    Trail.json ~status:Net.Http.Status.BadRequest ctx
      (Json.obj [ ("error", Json.string "decision 必须是 allow 或 deny") ])
  else
    match Oasis_thread.get state.threads thread_id with
    | None ->
        Trail.json ~status:Net.Http.Status.NotFound ctx
          (Json.obj [ ("error", Json.string "没有这个对话") ])
    | Some _ -> (
        match
          Oasis_thread.decide_approval state.threads ~id:thread_id
            ~approval_id ~decision ~reason ~decided_by:"user"
        with
        | Oasis_thread.Approval_missing ->
            Trail.json ~status:Net.Http.Status.NotFound ctx
              (Json.obj [ ("error", Json.string "没有这个批准请求") ])
        | Oasis_thread.Approval_already_decided a ->
            Trail.json ~status:Net.Http.Status.Conflict ctx
              (Json.obj
                [
                  ("error", Json.string "这个批准请求已经有结果，首个决定生效");
                  ("status", Json.string a.Oasis_thread.status);
                  ("reason", Json.string a.Oasis_thread.reason);
                  ("decided_ms", Json.int a.Oasis_thread.decided_ms);
                ])
        | Oasis_thread.Approval_decided a ->
            Oasis_thread.save state.threads ~path:(threads_file state);
            broadcast_event state ~type_:"approval_decided"
              ~request_id:a.Oasis_thread.request_id
              ~data:
                (Json.obj
                  [
                    ("thread", Json.string thread_id);
                    ("approval", Oasis_thread.approval_json a);
                    ("decision", Json.string decision);
                    ("reason", Json.string a.Oasis_thread.reason);
                  ]);
            Trail.json ctx
              (Json.obj
                [
                  ("ok", Json.bool true);
                  ("thread", Json.string thread_id);
                  ("approval", Json.string approval_id);
                  ("decision", Json.string decision);
                  ("status", Json.string a.Oasis_thread.status);
                  ("reason", Json.string a.Oasis_thread.reason);
                ]))

(** GET /api/approvals?thread=&limit=: the approval audit trail. Decisions
    stay on the thread in threads.json; this flattens them for the dashboard
    and the iOS app. *)
let handle_list_approvals = fun (state : state) (ctx : Trail.ctx) ->
  let limit =
    query_param ctx "limit" |> Option.and_then ~fn:Int.from_string_opt
    |> Option.unwrap_or ~default:50 |> max 1 |> min 200
  in
  let thread_filter = query_param ctx "thread" in
  let threads =
    match thread_filter with
    | Some id -> (
        match Oasis_thread.get state.threads id with
        | Some th -> [ th ]
        | None -> [])
    | None -> ConcurrentHashMap.values state.threads
  in
  let rows : (string * Oasis_thread.approval) list =
    List.concat
      (List.map threads ~fn:(fun (th : Oasis_thread.thread) ->
           List.map th.Oasis_thread.approvals ~fn:(fun (a : Oasis_thread.approval) ->
               (th.Oasis_thread.id, a))))
    |> List.sort ~compare:(fun ((_, a) : string * Oasis_thread.approval) ((_, b) : string * Oasis_thread.approval) ->
           Int.compare b.Oasis_thread.created_ms a.Oasis_thread.created_ms)
    |> List.take ~len:limit
  in
  Trail.json ctx
    (Json.obj
      [
        ( "approvals",
          Json.array
            (List.map rows ~fn:(fun (thread_id, a) ->
                 Json.obj
                   [
                     ("thread", Json.string thread_id);
                     ("approval", Oasis_thread.approval_json a);
                   ])) );
      ])

(** GET /api/thread/queue?thread=: follow-ups waiting for a free turn. *)
let handle_thread_queue = fun (state : state) (ctx : Trail.ctx) ->
  match query_param ctx "thread" |> Option.and_then ~fn:(Oasis_thread.get state.threads) with
  | None ->
      Trail.json ~status:Net.Http.Status.NotFound ctx
        (Json.obj [ ("error", Json.string "没有这个对话") ])
  | Some th ->
      Trail.json ctx
        (Json.obj
          [
            ("thread", Json.string th.Oasis_thread.id);
            ("state", Json.string (Oasis_thread.state_of th));
            ("queue", Oasis_thread.queue_json th);
          ])

(** POST /api/thread/queue/remove {"thread", "id"}: drops a queued message
    that has not started yet. *)
let handle_remove_queued = fun (state : state) (ctx : Trail.ctx) ->
  let body = parse_json_body ctx in
  let str k =
    Json.get_field k body |> Option.and_then ~fn:Json.get_string
    |> Option.unwrap_or ~default:""
  in
  let thread_id = str "thread" and queue_id = str "id" in
  match Oasis_thread.get state.threads thread_id with
  | None ->
      Trail.json ~status:Net.Http.Status.NotFound ctx
        (Json.obj [ ("error", Json.string "没有这个对话") ])
  | Some _ ->
      if
        Oasis_thread.remove_queued state.threads ~id:thread_id
          ~queue_id
      then (
        Oasis_thread.save state.threads ~path:(threads_file state);
        broadcast_event state ~type_:"thread_queue_changed" ~request_id:""
          ~data:
            (Json.obj
              [
                ("thread", Json.string thread_id);
                ("removed", Json.string queue_id);
              ]);
        Trail.json ctx
          (Json.obj [ ("ok", Json.bool true); ("thread", Json.string thread_id) ]))
      else
        Trail.json ~status:Net.Http.Status.NotFound ctx
          (Json.obj [ ("error", Json.string "没有这条排队消息") ])


(** POST /api/thread/delete {"id": thread | "task": request id, "files": bool}:
    removes a conversation (or a thread-less task) from the feed and from
    threads.json; running turns are stopped first. With [files] its
    workspace directory goes too. *)
let handle_delete = fun (state : state) (ctx : Trail.ctx) ->
  let body = parse_json_body ctx in
  let config = Sync.Atomic.get state.config in
  let str k = Json.get_field k body |> Option.and_then ~fn:Json.get_string |> Option.unwrap_or ~default:"" in
  let files = Json.get_field "files" body |> Option.and_then ~fn:Json.get_bool |> Option.unwrap_or ~default:false in
  let thread_id = str "id" and task_id = str "task" in
  let tasks =
    if not (String.is_empty thread_id) then
      List.filter (ConcurrentHashMap.values state.feed) ~fn:(fun t -> String.equal t.Oasis_feed.thread thread_id)
    else Oasis_feed.find state.feed task_id |> Option.map ~fn:(fun t -> [ t ]) |> Option.unwrap_or ~default:[]
  in
  let thread = if String.is_empty thread_id then None else Oasis_thread.get state.threads thread_id in
  if List.is_empty tasks && Option.is_none thread then
    Trail.json ~status:Net.Http.Status.NotFound ctx (Json.obj [ ("error", Json.string "没有这个任务") ])
  else (
    let stopped =
      List.filter tasks ~fn:(fun t -> String.equal t.Oasis_feed.status "running")
      |> List.filter ~fn:(fun t -> cancel_task state ~request_id:t.Oasis_feed.id ~reason:"user")
      |> List.length
    in
    let ids = List.map tasks ~fn:(fun t -> t.Oasis_feed.id) in
    let has_worktree =
      match thread with
      | Some th -> not (String.is_empty th.Oasis_thread.worktree_path)
      | None -> false
    in
    let worktree_removed = ref false in
    let branch_kept = ref "" in
    let worktree_error = ref "" in
    let race_removed = ref [] in
    let race_branches_kept = ref [] in
    let race_errors = ref [] in
    let archive_ran = ref false in
    let archive_ok = ref true in
    let archive_output = ref "" in
    let archive_skipped = ref false in
    let archive_failed_command = ref "" in
    if files then (
      match thread with
      | Some th
        when not (String.is_empty th.Oasis_thread.worktree_path)
             && Oasis_agent.is_dir th.Oasis_thread.worktree_path
             && not (List.is_empty th.Oasis_thread.repo_rules.Oasis_repo.rp_archive) ->
          if config.Oasis_config.run_repo_hooks then (
            let r =
              Oasis_hook.run ~cwd:th.Oasis_thread.worktree_path
                ~commands:th.Oasis_thread.repo_rules.Oasis_repo.rp_archive
                ~env:th.Oasis_thread.repo_rules.Oasis_repo.rp_env
                ~passthrough:th.Oasis_thread.repo_rules.Oasis_repo.rp_env_passthrough
                ~timeout_s:300
            in
            archive_ran := true;
            archive_ok := r.Oasis_hook.hr_ok;
            archive_output := r.Oasis_hook.hr_output;
            archive_failed_command := r.Oasis_hook.hr_failed_command)
          else archive_skipped := true
      | _ -> ());
    if files then (
      match thread with
      | Some th when not (String.is_empty th.Oasis_thread.worktree_path) -> (
          match
            Oasis_git.remove_worktree
              ~source_repo:th.Oasis_thread.source_repo
              ~worktree_path:th.Oasis_thread.worktree_path
              ~branch:th.Oasis_thread.branch
              ~base_ref:th.Oasis_thread.base_ref
          with
          | Ok r ->
              worktree_removed := r.Oasis_git.removed;
              branch_kept := r.Oasis_git.branch_kept
          | Error e -> worktree_error := e)
      | _ -> ());
    if files then (
      match thread with
      | Some th ->
          List.for_each th.Oasis_thread.races ~fn:(fun r ->
            List.for_each r.Oasis_thread.seats ~fn:(fun s ->
              if not (String.is_empty s.Oasis_thread.worktree_path) then
                match
                  Oasis_git.remove_worktree
                    ~source_repo:r.Oasis_thread.source_repo
                    ~worktree_path:s.Oasis_thread.worktree_path
                    ~branch:s.Oasis_thread.branch
                    ~base_ref:s.Oasis_thread.base_ref
                with
                | Ok x ->
                    if x.Oasis_git.removed then
                      race_removed := s.Oasis_thread.worktree_path :: !race_removed;
                    if not (String.is_empty x.Oasis_git.branch_kept) then
                      race_branches_kept := x.Oasis_git.branch_kept :: !race_branches_kept
                | Error e -> race_errors := e :: !race_errors))
      | None -> ());
    Oasis_feed.remove_where state.feed ~fn:(fun t -> List.any ids ~fn:(String.equal t.Oasis_feed.id));
    if Option.is_some thread then (
      ignore (Oasis_thread.remove state.threads ~id:thread_id);
      Oasis_thread.save state.threads ~path:(threads_file state));
    (* A worktree is never under the ordinary workspace root. Do not let the
       ordinary-directory cleanup touch the thread id when a worktree owns it. *)
    let workspaces =
      (match thread with
       | Some th when (not has_worktree) && not (String.is_empty th.Oasis_thread.workspace) -> [ th.Oasis_thread.workspace ]
       | _ -> [])
      @ List.filter_map tasks ~fn:(fun t -> if String.is_empty t.Oasis_feed.workspace then None else Some t.Oasis_feed.workspace)
      |> List.unique ~compare:String.compare
    in
    let removed = if files then List.filter workspaces ~fn:(fun id -> Oasis_workspace.remove config ~id) else [] in
    broadcast_event state ~type_:"thread_deleted" ~request_id:""
      ~data:(Json.obj [ ("thread", Json.string thread_id); ("tasks", Json.array (List.map ids ~fn:Json.string)) ]);
    Trail.json ctx
      (Json.obj
        [
          ("ok", Json.bool true);
          ("tasks", Json.int (List.length ids));
          ("stopped", Json.int stopped);
          ("workspaces_removed", Json.array (List.map removed ~fn:Json.string));
          ("workspaces_kept", Json.array (List.map (if files then [] else workspaces) ~fn:Json.string));
          ("worktree_removed", Json.bool !worktree_removed);
          ("archive_ran", Json.bool !archive_ran);
          ("archive_ok", Json.bool !archive_ok);
          ("archive_output", Json.string !archive_output);
          ("archive_skipped", Json.bool !archive_skipped);
          ("archive_failed_command", Json.string !archive_failed_command);
          ("race_worktrees_removed", Json.array (List.map (List.rev !race_removed) ~fn:Json.string));
          (
            "worktrees_kept",
            Json.array
              ((match thread with
                | Some th when (not files) && not (String.is_empty th.Oasis_thread.worktree_path) ->
                    [ Json.string th.Oasis_thread.worktree_path ]
                | _ -> [])
              @
              (match thread with
               | Some th when not files ->
                   List.concat
                     (List.map th.Oasis_thread.races ~fn:(fun r ->
                          List.filter_map r.Oasis_thread.seats ~fn:(fun s ->
                            if String.is_empty s.Oasis_thread.worktree_path then None
                            else Some (Json.string s.Oasis_thread.worktree_path))))
               | _ -> [])));
          (
            "branches_kept",
            Json.array
              ((if String.is_empty !branch_kept then [] else [ Json.string !branch_kept ])
              @ List.map (List.rev !race_branches_kept) ~fn:Json.string));
          ("race_worktree_errors", Json.array (List.map (List.rev !race_errors) ~fn:Json.string));
          ("worktree_error", if String.is_empty !worktree_error then Json.null else Json.string !worktree_error);
        ]))

(** POST /api/feed/cancel {"id"}: stops a running task (kills the agent
    process / drops the upstream wait); no failover, no health penalty. *)
let handle_cancel_task = fun (state : state) (ctx : Trail.ctx) ->
  let body = parse_json_body ctx in
  match Json.get_field "id" body |> Option.and_then ~fn:Json.get_string with
  | None -> Trail.json ~status:Net.Http.Status.BadRequest ctx (Json.obj [ ("error", Json.string "缺少 id") ])
  | Some id ->
      if cancel_task state ~request_id:id ~reason:"user" then Trail.json ctx (Json.obj [ ("ok", Json.bool true) ])
      else
        Trail.json ~status:Net.Http.Status.NotFound ctx
          (Json.obj [ ("error", Json.string "这个任务已经结束，或不是由本网关执行的") ])

let handle_rate_task = fun (state : state) (ctx : Trail.ctx) ->
  let body = parse_json_body ctx in
  let rating = Json.get_field "rating" body |> Option.and_then ~fn:Json.get_int |> Option.unwrap_or ~default:0 in
  let rating = if rating > 0 then 1 else if rating < 0 then -1 else 0 in
  let bad msg = Trail.json ~status:Net.Http.Status.BadRequest ctx (Json.obj [ ("error", Json.string msg) ]) in
  match Json.get_field "id" body |> Option.and_then ~fn:Json.get_string |> Option.and_then ~fn:(Oasis_feed.find state.feed) with
  | None -> Trail.json ~status:Net.Http.Status.NotFound ctx (Json.obj [ ("error", Json.string "unknown task") ])
  | Some t when not (String.equal t.Oasis_feed.status "ok") -> bad "only finished, successful tasks can be rated"
  | Some t when String.is_empty t.Oasis_feed.executor -> bad "task has no executor"
  | Some t ->
      let account = t.Oasis_feed.executor in
      let category = if String.is_empty t.Oasis_feed.category then "general" else t.Oasis_feed.category in
      if t.Oasis_feed.user_rating != 0 then
        Oasis_quality.unrecord state.quality ~account ~category ~score:(Oasis_quality.of_rating t.Oasis_feed.user_rating);
      if rating != 0 then Oasis_quality.record state.quality ~account ~category ~score:(Oasis_quality.of_rating rating);
      Oasis_quality.save state.quality ~path:(quality_file state);
      broadcast_event state ~type_:"task_rated" ~request_id:t.Oasis_feed.id
        ~data:(Json.obj [ ("by", Json.string "user"); ("rating", Json.int rating); ("executor", Json.string account) ]);
      let q = Oasis_quality.get state.quality ~account ~category in
      Trail.json ctx
        (Json.obj
          [
            ("ok", Json.bool true);
            ("rating", Json.int rating);
            ("executor", Json.string account);
            ("category", Json.string category);
            ("rated", Json.int q.Oasis_quality.n);
            ("mean", Json.int (Oasis_quality.mean q));
          ])

let handle_list_alerts = fun (state : state) (ctx : Trail.ctx) ->
  let alerts = Oasis_alerts.collect state ~home:(discover_home state) in
  Trail.json ctx (Json.obj [ ("alerts", Json.array (List.map alerts ~fn:Oasis_alerts.alert_json)) ])

let handle_reload = fun (state : state) (ctx : Trail.ctx) ->
  match state.config_path with
  | None ->
      Trail.json
        ~status:Net.Http.Status.BadRequest
        ctx
        (Json.obj [ ("error", Json.string "no config path (in-memory config)") ])
  | Some p -> (
      match Oasis_config.load p with
      | Error e ->
          Trail.json
            ~status:Net.Http.Status.BadRequest
            ctx
            (Json.obj [ ("error", Json.string e) ])
      | Ok config ->
          let _ = Sync.Atomic.set state.config config in
          Trail.json
            ctx
            (Json.obj
              [
                ("status", Json.string "reloaded");
                ("accounts", Json.int (List.length config.Oasis_config.accounts));
              ])
    )

let handle_list_inbox = fun (state : state) (ctx : Trail.ctx) ->
  let config = Sync.Atomic.get state.config in
  let agent_names =
    List.map config.Oasis_config.agents ~fn:(fun a -> a.Oasis_agent.name)
    @ [ "user" ]
  in
  Trail.json
    ctx
    (Json.obj
      [
        (
          "inboxes",
          Json.array
            (List.map agent_names ~fn:(fun name ->
              Json.obj
                [
                  ("agent", Json.string name);
                  ("unread", Json.int (Oasis_inbox.pending_count state.inbox ~agent:name));
                ]))
        );
      ])

let handle_inbox_reply = fun (state : state) (ctx : Trail.ctx) ->
  let body = parse_json_body ctx in
  match
    ( Json.get_field "to_agent" body |> Option.and_then ~fn:Json.get_string,
      Json.get_field "text" body |> Option.and_then ~fn:Json.get_string )
  with
  | (Some to_agent, Some text) ->
      (
        match Oasis_inbox.deliver state.inbox ~from:"user" ~to_agent ~text with
        | Ok id -> Trail.json ctx (Json.obj [ ("delivered", Json.string id) ])
        | Error e -> Trail.json ~status:Net.Http.Status.BadRequest ctx (Json.obj [ ("error", Json.string e) ])
      )
  | _ ->
      Trail.json
        ~status:Net.Http.Status.BadRequest
        ctx
        (Json.obj [ ("error", Json.string "to_agent and text required") ])
