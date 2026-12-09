open Std
open Std.Collections

module Json = Std.Data.Json

(** "Needs You" delivery: a macOS notification through the built-in
    [osascript], plus optional ntfy and webhook channels. Only the thread
    title and the asking agent are sent; the question text never leaves the
    gateway. Delivery runs on blocking lanes so a slow webhook cannot stall
    the turn that opened the gate. *)

let now_ms = Oasis_signals.now_ms

let array_of_list = fun items ->
  Array.init ~count:(List.length items)
    ~fn:(fun i -> List.get_unchecked items ~at:i)

(** One entry per thread: the last gate we notified for and when. A new gate
    id on the same thread is a new question; the interval only suppresses
    bursts. *)
let recent = ConcurrentHashMap.with_capacity ~size:64

let results = ConcurrentHashMap.with_capacity ~size:8

let last_at = Sync.Atomic.make 0

let should_notify = fun ~thread_id ~gate_id ~min_interval_ms ->
  let now = now_ms () in
  match ConcurrentHashMap.get recent ~key:thread_id with
  | Some (last_gate, _) when String.equal last_gate gate_id -> false
  | Some (_, last_ms) when now - last_ms < min_interval_ms -> false
  | _ ->
      ignore
        (ConcurrentHashMap.insert recent ~key:thread_id ~value:(gate_id, now));
      true

let record = fun ~channel ~ok ~detail ->
  ignore
    (ConcurrentHashMap.insert results ~key:channel
       ~value:
         (Json.obj
            [
              ("channel", Json.string channel);
              ("ok", Json.bool ok);
              ("detail", Json.string detail);
            ]));
  Sync.Atomic.set last_at (now_ms ())

let null_stdio = fun () ->
  {
    Process.stdin = Process.Stdin.Null;
    stdout = Process.Stdout.Null;
    stderr = Process.Stderr.Null;
  }

(** Run a short-lived helper, waiting up to [grace_n] * 10ms before killing
    it. The gateway tracks every child through [Oasis_proc], so this never
    leaves a zombie behind. *)
let run_program = fun ?(grace_n = 100) ~program ~args () ->
  match Oasis_proc.spawn ~program ~args ~stdio:(null_stdio ()) () with
  | Error e -> Error (Process.error_to_string e)
  | Ok proc ->
      let _ = Oasis_proc.reap ~grace_n ~after_kill_n:100 proc in
      (match Oasis_proc.try_wait proc with
      | Ok (Some (Process.Exited 0)) -> Ok "sent"
      | Ok (Some (Process.Exited n)) -> Error ("exit " ^ Int.to_string n)
      | Ok (Some (Process.Signaled n)) -> Error ("signal " ^ Int.to_string n)
      | _ -> Error "did not exit")

let is_file = fun path ->
  match Path.from_string path with
  | Error _ -> false
  | Ok p -> (
      match Fs.metadata p with
      | Ok m -> Fs.Metadata.is_file m
      | Error _ -> false)

let macos_available = fun () -> is_file "/usr/bin/osascript"

let macos_notify = fun ~title ~body ->
  if not (macos_available ()) then Error "osascript not found"
  else
    let script =
      "on run argv\n"
      ^ "display notification (item 1 of argv) with title \"Oasis\" subtitle (item 2 of argv)\n"
      ^ "end run"
    in
    run_program ~program:"/usr/bin/osascript"
      ~args:[| "-e"; script; "--"; body; title |] ()

let curl_post = fun ~url ~headers ~body ->
  let header_args =
    List.concat
      (List.map headers ~fn:(fun (k, v) -> [ "-H"; k ^ ": " ^ v ]))
  in
  let args =
    array_of_list
      ([ "--silent"; "--show-error"; "--max-time"; "10"; "-X"; "POST" ]
      @ header_args @ [ "--data-raw"; body; url ])
  in
  let program = if is_file "/usr/bin/curl" then "/usr/bin/curl" else "curl" in
  run_program ~program ~args ~grace_n:1200 ()

let ntfy_notify = fun ~verb ~(config : Oasis_config.t) ~title ~agent ->
  let n = config.Oasis_config.notify in
  let headers =
    [ ("Title", "Oasis"); ("Tags", "bell"); ("Priority", "high") ]
    @
    match n.notify_ntfy_token_env with
    | None -> []
    | Some var -> (
        match Env.var Env.String ~name:var with
        | Some token when not (String.is_empty (String.trim token)) ->
            [ ("Authorization", "Bearer " ^ String.trim token) ]
        | _ -> [])
  in
  curl_post ~url:n.notify_ntfy_url ~headers
    ~body:("Oasis: " ^ title ^ " — " ^ agent ^ " 在等你" ^ verb)

(** The webhook body deliberately has no question text. *)
let webhook_payload = fun ~thread_id ~gate_id ~title ~agent ->
  Json.obj
    [
      ("type", Json.string "needs_you");
      ("thread", Json.string thread_id);
      ("gate", Json.string gate_id);
      ("title", Json.string title);
      ("agent", Json.string agent);
      ("state", Json.string "waiting_input");
      ("created_ms", Json.int (now_ms ()));
    ]

let webhook_notify = fun ~(config : Oasis_config.t) ~thread_id ~gate_id ~title
    ~agent ->
  let payload =
    Json.to_string (webhook_payload ~thread_id ~gate_id ~title ~agent)
  in
  curl_post ~url:config.Oasis_config.notify.notify_webhook_url
    ~headers:[ ("Content-Type", "application/json") ]
    ~body:payload

let notify_needs_you = fun ?(force = false) ~(config : Oasis_config.t)
    ~thread_id ~gate_id ~title ~agent () ->
  let n = config.Oasis_config.notify in
  if n.notify_enabled then
    let interval_ms = max 0 n.notify_min_interval_s * 1000 in
    if force || should_notify ~thread_id ~gate_id ~min_interval_ms:interval_ms
    then (
      let subtitle =
        let t = String.trim title in
        if String.is_empty t then thread_id else Oasis_steps.clip t 80
      in
      let who =
        let a = String.trim agent in
        if String.is_empty a then "agent" else a
      in
      let body = who ^ " 在等你回答" in
      if n.notify_macos then
        ignore
          (Runtime.spawn_blocked (fun () ->
             (match macos_notify ~title:subtitle ~body with
             | Ok detail -> record ~channel:"macos" ~ok:true ~detail
             | Error e -> record ~channel:"macos" ~ok:false ~detail:e);
             Ok ()));
      if not (String.is_empty n.notify_ntfy_url) then
        ignore
          (Runtime.spawn_blocked (fun () ->
             (match ntfy_notify ~verb:"回答" ~config ~title:subtitle ~agent:who with
             | Ok detail -> record ~channel:"ntfy" ~ok:true ~detail
             | Error e -> record ~channel:"ntfy" ~ok:false ~detail:e);
             Ok ()));
      if not (String.is_empty n.notify_webhook_url) then
        ignore
          (Runtime.spawn_blocked (fun () ->
             (match
                webhook_notify ~config ~thread_id ~gate_id ~title:subtitle
                  ~agent:who
              with
             | Ok detail -> record ~channel:"webhook" ~ok:true ~detail
             | Error e -> record ~channel:"webhook" ~ok:false ~detail:e);
             Ok ())))

(** The approval webhook also carries no tool arguments, only the thread,
    the approval id and the agent. *)
let approval_webhook_payload = fun ~thread_id ~approval_id ~title ~agent
    ~tool ->
  Json.obj
    [
      ("type", Json.string "needs_approval");
      ("thread", Json.string thread_id);
      ("approval", Json.string approval_id);
      ("title", Json.string title);
      ("agent", Json.string agent);
      ("tool", Json.string tool);
      ("state", Json.string "waiting_approval");
      ("created_ms", Json.int (now_ms ()));
    ]

let notify_needs_approval = fun ?(force = false) ~(config : Oasis_config.t)
    ~thread_id ~approval_id ~title ~agent ~tool () ->
  let n = config.Oasis_config.notify in
  if n.notify_enabled then
    let interval_ms = max 0 n.notify_min_interval_s * 1000 in
    if force || should_notify ~thread_id ~gate_id:approval_id ~min_interval_ms:interval_ms
    then (
      let subtitle =
        let t = String.trim title in
        if String.is_empty t then thread_id else Oasis_steps.clip t 80
      in
      let who =
        let a = String.trim agent in
        if String.is_empty a then "agent" else a
      in
      let body =
        who ^ " 请求批准 " ^ Oasis_steps.clip (String.trim tool) 60
      in
      if n.notify_macos then
        ignore
          (Runtime.spawn_blocked (fun () ->
             (match macos_notify ~title:subtitle ~body with
             | Ok detail -> record ~channel:"macos" ~ok:true ~detail
             | Error e -> record ~channel:"macos" ~ok:false ~detail:e);
             Ok ()));
      if not (String.is_empty n.notify_ntfy_url) then
        ignore
          (Runtime.spawn_blocked (fun () ->
             (match ntfy_notify ~verb:"批准" ~config ~title:subtitle ~agent:who with
             | Ok detail -> record ~channel:"ntfy" ~ok:true ~detail
             | Error e -> record ~channel:"ntfy" ~ok:false ~detail:e);
             Ok ()));
      if not (String.is_empty n.notify_webhook_url) then
        ignore
          (Runtime.spawn_blocked (fun () ->
             let payload =
               Json.to_string
                 (approval_webhook_payload ~thread_id ~approval_id
                    ~title:subtitle ~agent:who ~tool)
             in
             (match
                curl_post ~url:n.notify_webhook_url
                  ~headers:[ ("Content-Type", "application/json") ]
                  ~body:payload
              with
             | Ok detail -> record ~channel:"webhook" ~ok:true ~detail
             | Error e -> record ~channel:"webhook" ~ok:false ~detail:e);
             Ok ())))

(** Re-announce gates that were already open when the gateway started. The
    in-memory dedup table is empty after a restart, so this fires once. *)
let scan_open_gates = fun ~(config : Oasis_config.t)
    ~(threads : Oasis_thread.t) ->
  ignore
    (List.map (ConcurrentHashMap.values threads)
       ~fn:(fun (th : Oasis_thread.thread) ->
         match List.rev (Oasis_thread.open_gates th) with
         | g :: _ ->
             notify_needs_you ~config ~thread_id:th.Oasis_thread.id
               ~gate_id:g.Oasis_thread.gate_id ~title:th.Oasis_thread.title
               ~agent:g.Oasis_thread.asked_by ()
         | [] -> ()))

let test = fun ~(config : Oasis_config.t) ->
  notify_needs_you ~force:true ~config ~thread_id:"__notify_test__"
    ~gate_id:("test-" ^ Int.to_string (now_ms ()))
    ~title:"Oasis 通知测试" ~agent:"test" ()

let status_json = fun ~(config : Oasis_config.t) ->
  let n = config.Oasis_config.notify in
  Json.obj
    [
      ("enabled", Json.bool n.notify_enabled);
      ("macos", Json.bool n.notify_macos);
      ("ntfy_configured", Json.bool (not (String.is_empty n.notify_ntfy_url)));
      ("webhook_configured", Json.bool (not (String.is_empty n.notify_webhook_url)));
      ("min_interval_s", Json.int n.notify_min_interval_s);
      ("last_at_ms", Json.int (Sync.Atomic.get last_at));
      ("last", Json.array (ConcurrentHashMap.values results));
    ]
