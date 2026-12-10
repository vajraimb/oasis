open Std
open Std.Collections

(** Follow-up scheduler. A thread may have at most one running turn; while it
    is busy, later messages wait in [Oasis_thread.queue]. After the turn ends
    the scheduler replays the oldest queued request through the normal chat
    path, so worktree, agent session and routing behave exactly as a direct
    follow-up. It also resumes a thread after an answered [oasis_ask_user]
    gate when the asking turn had already finished. *)

module Trail = Oasis_net.Trail
module Json = Std.Data.Json

open Oasis_state

let draining = ConcurrentHashMap.with_capacity ~size:64

let busy = fun id -> Option.is_some (ConcurrentHashMap.get draining ~key:id)

(** A request context for an internally generated turn. [Trail.json] only
    records an action on it, which nobody consumes; that is fine because the
    replayed request is always non-streaming and its result lands in the feed
    and thread store. *)
let synthetic_ctx = fun ~headers ~body ->
  let uri =
    match Net.Uri.from_string "http://127.0.0.1/v1/chat/completions" with
    | Ok u -> u
    | Error _ -> Net.Uri.from_string "http://127.0.0.1/" |> Result.unwrap
  in
  let req =
    Net.Http.Request.create Net.Http.Method.Post uri
    |> fun r ->
    Net.Http.Request.with_headers r (Net.Http.Header.from_list headers)
    |> fun r -> Net.Http.Request.with_body r body
  in
  let peer =
    Net.Addr.from_host_and_port ~host:"127.0.0.1" ~port:0 |> Result.unwrap
  in
  {
    Trail.req;
    peer;
    conn_id = 0;
    acceptor_id = 0;
    assigns = [];
    resp_headers = [];
    halted = false;
    action = None;
  }

let transcript_of = fun (th : Oasis_thread.thread) ->
  Oasis_thread.history th ~max_chars:30000
  |> List.map ~fn:(fun (x : Oasis_thread.turn) ->
         "user: " ^ x.Oasis_thread.prompt ^ "\nassistant: " ^ x.Oasis_thread.answer)
  |> String.concat "\n\n"

let body_without_stream = fun body ->
  match Json.from_string body with
  | Ok (Json.Object fields) ->
      Json.to_string
        (Json.obj
           (List.map fields ~fn:(fun (k, v) ->
                if String.equal k "stream" then (k, Json.bool false) else (k, v))))
  | _ -> body

let run_chat = fun (state : state) ~thread_id ~headers ~body ->
  try
    let body = body_without_stream body in
    match Json.from_string body with
    | Error _ -> ()
    | Ok _ ->
        let ctx =
          synthetic_ctx
            ~headers:(("X-Oasis-Thread", thread_id) :: headers)
            ~body
        in
        ignore (Oasis_exec_account.handle_chat state ctx)
  with _ -> ()

(** Runs [f] once for a thread, in a fiber, and keeps the scheduler from
    starting a second turn for the same thread before [task_started] lands. *)
let with_drain = fun (state : state) ~thread_id f ->
  if busy thread_id then ()
  else (
    ignore (ConcurrentHashMap.insert draining ~key:thread_id ~value:());
    ignore
      (spawn (fun () ->
           (try f () with _ -> ());
           ignore (ConcurrentHashMap.remove draining ~key:thread_id);
           Ok ()));
    ())

let resume_gate = fun (state : state) ~thread_id ~gate_id ->
  match Oasis_thread.get state.threads thread_id with
  | None -> ()
  | Some th -> (
      match Oasis_thread.find_gate th ~gate_id with
      | Some g when String.equal g.Oasis_thread.status "answered" ->
          let agent =
            if not (String.is_empty g.Oasis_thread.asked_by) then
              g.Oasis_thread.asked_by
            else
              match Oasis_thread.last_turn th with
              | Some x -> x.Oasis_thread.executor
              | None -> ""
          in
          let prompt =
            "你之前问用户：\n" ^ g.Oasis_thread.question ^ "\n\n用户回答：\n"
            ^ g.Oasis_thread.answer
            ^ "\n\n请基于这个回答继续完成原来的任务。不要重复提问；如果上一轮已经处理过这个回答，只需确认并继续。"
          in
          let prompt =
            match Oasis_thread.session_of th ~agent with
            | Some _ -> prompt
            | None -> prompt ^ "\n\n[之前的对话]\n" ^ transcript_of th
          in
          let body =
            Json.to_string
              (Json.obj
                 [
                   ( "messages",
                     Json.array
                       [
                         Json.obj
                           [
                             ("role", Json.string "user");
                             ("content", Json.string prompt);
                           ];
                       ] );
                   ("stream", Json.bool false);
                 ])
          in
          let headers =
            [
              ("X-Oasis-Mode", "agent");
              ("X-Oasis-Source", "gate");
            ]
            @ if String.is_empty agent then [] else [ ("X-Oasis-Agent", agent) ]
          in
          with_drain state ~thread_id (fun () ->
              match Oasis_thread.get state.threads thread_id with
              | Some current when not (Oasis_thread.has_running_turn current) ->
                  Oasis_thread.clear_gate_resume state.threads ~id:thread_id
                    ~gate_id;
                  run_chat state ~thread_id ~headers ~body
              | _ -> ())
      | _ -> ())

(** Continuation prompt after a subscription quota reset. With a CLI session
    the agent already has the earlier context, so only the instruction is
    sent; without one, the transcript is replayed. *)
let quota_prompt = fun (th : Oasis_thread.thread) (last : Oasis_thread.turn) ~has_session ->
  let base =
    "[Oasis] 上一轮因为额度用完中断了。现在额度已经重置，请从停下的地方继续完成原来的任务。"
    ^ "不要重复已经完成的内容；如果任务已经完成，简要说明结果。\n\n上一轮的错误："
    ^ Oasis_steps.clip last.Oasis_thread.error 800
  in
  if has_session then base
  else base ^ "\n\n[之前的对话]\n" ^ transcript_of th

(** Starts the same agent, in the same worktree and CLI session, after its
    quota reset time. The turn is claimed before the request is replayed so
    a second scheduler tick cannot start it twice. *)
let resume_quota = fun (state : state) ~thread_id ->
  let now = Oasis_signals.now_ms () in
  match Oasis_thread.get state.threads thread_id with
  | None -> ()
  | Some th when Oasis_thread.has_running_turn th -> ()
  | Some th -> (
      match Oasis_thread.last_turn th with
      | Some last
        when String.equal last.Oasis_thread.status "failed"
             && last.Oasis_thread.quota_known
             && last.Oasis_thread.quota_until_ms > 0
             && last.Oasis_thread.quota_until_ms <= now
             && not (String.is_empty last.Oasis_thread.executor) -> (
          let agent_name = last.Oasis_thread.executor in
          let config = Sync.Atomic.get state.config in
          let parked = Oasis_signals.is_parked (Oasis_signals.get state.signals agent_name) now in
          if parked then ()
          else
            match Oasis_thread.claim_quota_resume state.threads ~id:thread_id ~now_ms:now with
            | None -> ()
            | Some claimed ->
                let agent_ok =
                  match Oasis_exec_agent.find_agent config agent_name with
                  | Some a -> a.Oasis_agent.enabled
                  | None -> false
                in
                let session = Oasis_thread.session_of th ~agent:agent_name in
                let prompt = quota_prompt th claimed ~has_session:(Option.is_some session) in
                let body =
                  Json.to_string
                    (Json.obj
                       [
                         ( "messages",
                           Json.array
                             [
                               Json.obj
                                 [
                                   ("role", Json.string "user");
                                   ("content", Json.string prompt);
                                 ];
                             ] );
                         ("stream", Json.bool false);
                       ])
                in
                let headers =
                  [
                    ("X-Oasis-Mode", "agent");
                    ("X-Oasis-Source", "quota-resume");
                  ]
                  @ if agent_ok then [ ("X-Oasis-Agent", agent_name) ] else []
                in
                with_drain state ~thread_id (fun () ->
                    match Oasis_thread.get state.threads thread_id with
                    | Some current when not (Oasis_thread.has_running_turn current) ->
                        run_chat state ~thread_id ~headers ~body
                    | _ -> ()))
      | _ -> ())

let run_next_queued = fun (state : state) ~thread_id ->
  with_drain state ~thread_id (fun () ->
      match Oasis_thread.get state.threads thread_id with
      | Some current
        when (not (Oasis_thread.has_running_turn current))
             && (not (Oasis_thread.has_open_gate current))
             && not (Oasis_thread.has_open_approval current) -> (
          match Oasis_thread.pop_queue state.threads ~id:thread_id with
          | Some q ->
              let headers =
                ("X-Oasis-Source", "queue") :: q.Oasis_thread.headers
              in
              run_chat state ~thread_id ~headers ~body:q.Oasis_thread.body
          | None -> ())
      | _ -> ())

let drain_thread = fun (state : state) (th : Oasis_thread.thread) ->
  if busy th.Oasis_thread.id then ()
  else if Oasis_thread.has_running_turn th then ()
  else if Oasis_thread.has_open_gate th then ()
  else if Oasis_thread.has_open_approval th then ()
  else
    match Oasis_thread.pending_gate th with
    | Some g ->
        resume_gate state ~thread_id:th.Oasis_thread.id
          ~gate_id:g.Oasis_thread.gate_id
    | None ->
        if Oasis_thread.pending_quota_resume th ~now_ms:(Oasis_signals.now_ms ()) then
          resume_quota state ~thread_id:th.Oasis_thread.id
        else if Oasis_thread.queue_len th > 0 then
          run_next_queued state ~thread_id:th.Oasis_thread.id

let drain_all = fun (state : state) ->
  ConcurrentHashMap.values state.threads
  |> List.for_each ~fn:(fun th -> drain_thread state th)

(** Polling is enough: turns are long, and a one-second delay after a turn
    ends is invisible next to the work itself. Every minute the same loop
    also drops finished async task results that nobody polled any more. *)
let start = fun (state : state) ->
  let ticks = ref 0 in
  let rec loop () =
    sleep (Time.Duration.from_secs 1);
    (try drain_all state with _ -> ());
    ticks := !ticks + 1;
    if !ticks mod 60 = 0 then
      ignore
        (Oasis_task.prune state.tasks ~now_ms:(Oasis_signals.now_ms ())
           ~ttl_ms:Oasis_task.default_ttl_ms);
    loop ()
  in
  ignore (spawn loop)
