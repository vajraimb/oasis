open Std
open Std.Collections

(** Committee mode: the same question goes to 2–3 chosen members in parallel.
    A member is an API account or a local agent. Each answer lands on the
    task timeline as it arrives. A seat that is still silent when its limit
    runs out is failed and stopped; the router then picks one model to
    summarize whoever answered. The reply is that summary followed by every
    member's own answer. *)

module Trail = Oasis_net.Trail
module Json = Std.Data.Json

open Oasis_state
open Oasis_ws
open Oasis_upstream
open Oasis_decisions

let min_members = 2

let max_members = 3

(** A seat that is still silent after this many seconds is a failed member.
    The people who already answered are still summarized. [X-Oasis-Timeout]
    replaces the number. A normal chat has no such limit. *)
let default_seat_timeout_s = 180

(** ["a, b,a"] → [["a"; "b"]] *)
let parse_members = fun (header : string) ->
  String.split_on_char ',' header
  |> List.map ~fn:String.trim
  |> List.filter ~fn:(fun s -> not (String.is_empty s))
  |> List.fold_left ~init:[] ~fn:(fun acc m -> if List.any acc ~fn:(String.equal m) then acc else acc @ [ m ])

type Message.t +=
  | Committee_agent_result of (string, string) result
  | Committee_agent_spawned of Process.t
  | Committee_synth of (string * string) option

(** Runs an agent without forwarding each stdout line back to this actor.
    Line-by-line forwarding fills the mailbox, the reader stops, and the
    CLI blocks once its stdout pipe is full. *)
let run_agent = fun ~agent ~model ~prompt ->
  let reply_to = self () in
  let _ =
    Runtime.spawn_blocked (fun () ->
      let res =
        Oasis_agent.collect
          ~on_spawn:(fun p -> send reply_to (Committee_agent_spawned p))
          ~agent
          ~model
          ~prompt
          ()
      in
      send reply_to (Committee_agent_result res);
      Ok ())
  in
  let proc = ref None in
  let selector msg =
    match msg with
    | Committee_agent_result r -> Select (`Result r)
    | Committee_agent_spawned p -> Select (`Spawned p)
    | Task_cancel reason -> Select (`Cancel reason)
    | _ -> Skip
  in
  let rec wait () =
    match receive ~selector () with
    | `Result res -> res
    | `Spawned p ->
        proc := Some p;
        wait ()
    | `Cancel reason ->
        (match !proc with
         | Some p -> ignore (Runtime.spawn_blocked (fun () -> Oasis_agent.kill_group p; Ok ()))
         | None -> ());
        Error (cancel_error reason)
  in
  wait ()

type seat =
  | Seat_account of Oasis_config.account
  | Seat_agent of Oasis_agent.agent

let seat_key = fun seat ->
  match seat with
  | Seat_account a -> "account:" ^ a.Oasis_config.name
  | Seat_agent a -> "agent:" ^ a.Oasis_agent.name

(** Shown in the answer and on the timeline. Agents are marked so a summary
    can tell them apart from an account of the same name. *)
let seat_label = fun seat ->
  match seat with
  | Seat_account a -> a.Oasis_config.name
  | Seat_agent a -> a.Oasis_agent.name ^ "（agent）"

let drop_prefix = fun s prefix ->
  if String.starts_with ~prefix s then
    let n = String.length prefix in
    Some (String.sub s ~offset:n ~len:(String.length s - n))
  else None

let find_agent = fun (config : Oasis_config.t) name ->
  List.find config.Oasis_config.agents ~fn:(fun a -> String.equal a.Oasis_agent.name name)

let account_seat = fun (config : Oasis_config.t) name ->
  match Oasis_config.find_account config name with
  | Some a when a.Oasis_config.enabled -> Ok (Seat_account a)
  | Some _ -> Error "disabled"
  | None -> Error "missing"

let agent_seat = fun (config : Oasis_config.t) name ->
  match find_agent config name with
  | Some a when a.Oasis_agent.enabled -> Ok (Seat_agent a)
  | Some _ -> Error "disabled"
  | None -> Error "missing"

(** [agent:name] and [account:name] pick a kind. A bare name is an account
    when one exists, otherwise an agent. *)
let resolve_member = fun (config : Oasis_config.t) token ->
  match drop_prefix token "agent:" with
  | Some name when not (String.is_empty name) -> agent_seat config name
  | Some _ -> Error "missing"
  | None -> (
      match drop_prefix token "account:" with
      | Some name when not (String.is_empty name) -> account_seat config name
      | Some _ -> Error "missing"
      | None -> (
          match Oasis_config.find_account config token with
          | Some a when a.Oasis_config.enabled -> Ok (Seat_account a)
          | Some _ -> Error "disabled"
          | None -> agent_seat config token))

(** One non-stream call to one account, outside routing and fallback;
    signals and the ledger are updated like any attempt. *)
let call_account = fun (state : state) (config : Oasis_config.t) ~(name : string) ~(messages : Json.t) ->
  match Oasis_config.find_account config name with
  | None -> Error "unknown_account"
  | Some account -> (
      let model = List.head account.Oasis_config.models |> Option.unwrap_or ~default:"" in
      let anthropic = String.equal account.Oasis_config.protocol "anthropic" in
      let auth_headers =
        match Oasis_config.api_key_of account with
        | Some k ->
            if anthropic then [ ("x-api-key", k); ("anthropic-version", "2023-06-01") ]
            else [ ("Authorization", "Bearer " ^ k) ]
        | None -> []
      in
      let req_body =
        if anthropic then
          Oasis_anthropic.to_request ~thinking:account.Oasis_config.thinking ~model ~messages
            ~max_tokens:(anthropic_max_tokens config ~model None) ~stream:false
        else upstream_body ~model ~messages ~max_tokens:None ~stream:false ()
      in
      let (scheme, host, port_opt, path_prefix) = parse_base_url account.Oasis_config.base_url in
      let headers = ("Content-Type", "application/json") :: ("Host", host) :: ("Connection", "close") :: auth_headers in
      let _ = Oasis_signals.update state.signals name ~fn:Oasis_signals.mark_in_flight in
      match
        blocking_call ~connect_ip:account.Oasis_config.connect_ip ~scheme ~host
          ~port:(port_opt |> Option.unwrap_or ~default:443)
          ~path:(chat_path_of ~protocol:account.Oasis_config.protocol path_prefix)
          ~headers ~body:req_body ()
      with
      | Error err when Option.is_some (cancel_reason_of err) ->
          let _ = Oasis_signals.update state.signals name ~fn:Oasis_signals.release_in_flight in
          Error err
      | Error err ->
          let _ = apply_failure state config ~account:name ~status:None ~body:"" ~err in
          Error err
      | Ok (200, resp, latency_ms) ->
          let conv = if anthropic then Oasis_anthropic.from_response resp |> Json.to_string else resp in
          let (in_t, out_t, cache_t) = extract_usage conv in
          let cost = cost_of config name model in_t out_t cache_t in
          Oasis_ledger.record state.ledger ~account:name ~model ~in_tokens:in_t ~out_tokens:out_t ~cache_tokens:cache_t
            ~cost_nano:cost ~latency_ms ~status:"ok" ();
          let text = response_text conv in
          if String.is_empty (String.trim text) then (
            let _ = Oasis_signals.update state.signals name ~fn:(Oasis_signals.record_latency ~latency_ms) in
            Error "empty_answer"
          ) else (
            let _ =
              Oasis_signals.update state.signals name ~fn:(fun s ->
                Oasis_signals.record_success s ~latency_ms ~tokens:(in_t + out_t) (Oasis_signals.now_ms ()))
            in
            Ok (text, latency_ms)
          )
      | Ok (status, resp, _) ->
          let err = "upstream_http_" ^ Int.to_string status ^ ": " ^ Oasis_steps.clip resp 300 in
          let _ = apply_failure state config ~account:name ~status:(Some status) ~body:resp ~err in
          Error err
    )

(** One headless agent run. With [shared], every member works in the
    directory the user named. [dir] is an explicit, Oasis-created directory
    (a race worktree) and bypasses the per-agent allow-list, like the normal
    worktree path does. Otherwise an agent with no workdir of its own gets a
    private directory under the conversation, so parallel members do not
    share a tree and nothing is written into the gateway's directory. *)
let call_agent = fun (state : state) (config : Oasis_config.t) ~workspace ?shared ?dir ~body
    (agent : Oasis_agent.agent) ->
  let placed =
    match dir with
    | Some d when not (String.is_empty d) -> Ok { agent with Oasis_agent.workdir = d }
    | _ -> (
        match shared with
        | Some d -> Oasis_agent.use_workdir agent d
        | None when not (String.is_empty agent.Oasis_agent.workdir) -> Ok agent
        | None ->
            let id = workspace ^ "-" ^ agent.Oasis_agent.name in
            match Oasis_workspace.prepare config ~id with
            | Ok dir -> Ok { agent with Oasis_agent.workdir = dir }
            | Error e -> Error e)
  in
  match placed with
  | Error e -> Error e
  | Ok agent ->
      let name = agent.Oasis_agent.name in
      let _ = Oasis_signals.update state.signals name ~fn:Oasis_signals.mark_in_flight in
      let t0 = Time.Instant.now () in
      let model = List.head agent.Oasis_agent.models |> Option.unwrap_or ~default:"" in
      let prompt = Oasis_exec_agent.agent_prompt_of_body body in
      match run_agent ~agent ~model ~prompt with
      | Error err when Option.is_some (cancel_reason_of err) ->
          let _ = Oasis_signals.update state.signals name ~fn:Oasis_signals.release_in_flight in
          Error err
      | Error err ->
          let _ =
            Oasis_signals.update state.signals name ~fn:(fun s ->
              Oasis_signals.record_failure s ~error:err (Oasis_signals.now_ms ()))
          in
          Error err
      | Ok text ->
          let latency_ms = Time.Duration.to_millis (Time.Instant.elapsed t0) in
          if String.is_empty (String.trim text) then (
            let _ = Oasis_signals.update state.signals name ~fn:(Oasis_signals.record_latency ~latency_ms) in
            Error "empty_answer"
          ) else (
            let _ =
              Oasis_signals.update state.signals name ~fn:(fun s ->
                Oasis_signals.record_success s ~latency_ms ~tokens:(String.length text / 4) (Oasis_signals.now_ms ()))
            in
            Ok (text, latency_ms)
          )

let call_seat = fun (state : state) (config : Oasis_config.t) ~workspace ?shared ?dir ~body seat ->
  match seat with
  | Seat_account account ->
      let messages = Json.get_field "messages" body |> Option.unwrap_or ~default:(Json.array []) in
      call_account state config ~name:account.Oasis_config.name ~messages
  | Seat_agent agent -> call_agent state config ~workspace ?shared ?dir ~body agent

let synthesis_prompt = fun ~(question : string) (answers : (string * string) list) ->
  "下面是 " ^ Int.to_string (List.length answers) ^ " 位 AI 对同一个问题的回答。请你作为主持人写一份汇总：先给出综合结论，"
  ^ "再分别列出各方共识、主要分歧（标明是谁的观点）和各自独到之处；发现明显错误要指出。不要逐段复述原文，不要加总标题（外层已有），小节用加粗短语而不是 # 标题，用问题的语言作答。\n\n"
  ^ "【问题】\n" ^ Oasis_steps.clip question 6000 ^ "\n\n"
  ^ String.concat "\n\n" (List.map answers ~fn:(fun (name, text) -> "【" ^ name ^ " 的回答】\n" ^ Oasis_steps.clip text 12000))

let completion_json = fun ~request_id ~(content : string) (extra : (string * Json.t) list) ->
  Json.obj
    ([
       ("id", Json.string ("chatcmpl-" ^ request_id));
       ("object", Json.string "chat.completion");
       ("model", Json.string "oasis-committee");
       (
         "choices",
         Json.array
           [
             Json.obj
               [
                 ("index", Json.int 0);
                 ("message", Json.obj [ ("role", Json.string "assistant"); ("content", Json.string content) ]);
                 ("finish_reason", Json.string "stop");
               ];
           ]
       );
     ]
    @ extra)

let safe_label = fun name ->
  let n = String.length name in
  let rec go i acc =
    if i >= n then acc
    else
      let c = String.get_unchecked name ~at:i in
      let ok =
        (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
        || (c >= '0' && c <= '9') || Char.equal c '-' || Char.equal c '_'
      in
      let c = if ok then c else '-' in
      go (i + 1) (acc ^ String.make ~len:1 ~char:c)
  in
  let s = go 0 "" in
  if String.is_empty s then "seat" else s

(** Human-readable footer for a race answer. The worktrees stay around so
    the dashboard can render each seat's diff; nothing is merged. *)
let race_note = fun (seats : Oasis_thread.race_seat list) ->
  let lines =
    List.map seats ~fn:(fun s ->
      "- " ^ s.Oasis_thread.seat_name ^ "：`" ^ s.Oasis_thread.branch ^ "`"
      ^ (if String.equal s.Oasis_thread.status "ok" then "" else "（" ^ s.Oasis_thread.error ^ "）"))
  in
  "\n\n---\n\n**Race**：每个席位在独立 worktree 上运行，没有自动合并。分支：\n"
  ^ String.concat "\n" lines

let handle = fun (state : state) (ctx : Trail.ctx) (body : Json.t) ~(members : string list) ~(category : string)
    ~(goal : Oasis_router.goal) ~(request_id : string) ~(workspace : string) ~(workdir : string option)
    ~(seat_timeout_s : int) ~(race : bool) ~(source_repo : string option) ->
  let config = Sync.Atomic.get state.config in
  let reject msg =
    emit_task_done ~error:msg state ~request_id ~chosen:None ~attempts:0 ~ok:false;
    Trail.json ~status:Net.Http.Status.BadRequest ctx (Json.obj [ ("error", Json.string msg) ])
  in
  let resolved = List.map members ~fn:(fun token -> (token, resolve_member config token)) in
  let unusable = List.filter_map resolved ~fn:(fun (token, r) -> match r with Error _ -> Some token | Ok _ -> None) in
  let seats =
    List.fold_left resolved ~init:[] ~fn:(fun acc (token, r) ->
      match r with
      | Error _ -> acc
      | Ok seat ->
          if List.any acc ~fn:(fun (_, s) -> String.equal (seat_key s) (seat_key seat)) then acc
          else acc @ [ (token, seat) ])
  in
  let n = List.length members in
  if n < min_members || n > max_members then reject "委员会需要 2–3 个不同的成员"
  else if not (List.is_empty unusable) then reject ("这些成员不存在或已停用：" ^ String.concat "、" unusable)
  else if List.length seats < min_members then reject "委员会需要 2–3 个不同的成员"
  else
    let race_id = if race then Some (Oasis_thread.new_race_id ()) else None in
    let shared =
      if race then Ok None
      else
        match workdir with
        | None -> Ok None
        | Some raw -> (
            match List.find config.Oasis_config.agents ~fn:(fun a -> a.Oasis_agent.enabled) with
            | None -> Ok None
            | Some probe -> (
                match Oasis_agent.use_workdir probe raw with
                | Error e -> Error e
                | Ok a when String.is_empty a.Oasis_agent.workdir -> Ok None
                | Ok a -> Ok (Some a.Oasis_agent.workdir)))
    in
    let race_infos = ref [] in
    let race_setup =
      if not race then Ok ()
      else
        match source_repo with
        | None -> Error "race 需要 X-Oasis-Source-Repo 指向一个 git 仓库"
        | Some repo ->
            if Option.is_some workdir then
              Error "race 不能用 X-Oasis-Workdir；每个席位使用自己的 worktree"
            else if
              List.any seats ~fn:(fun (_, s) ->
                match s with Seat_account _ -> true | Seat_agent _ -> false)
            then Error "race 只支持本地 agent 席位，不支持 API 账户"
            else
              match Oasis_git.head_commit repo with
              | Error e -> Error ("cannot read HEAD: " ^ e)
              | Ok base ->
                  let rec create acc = function
                    | [] -> Ok (List.rev acc)
                    | (i, (_, seat)) :: rest ->
                        let name =
                          match seat with
                          | Seat_agent a -> a.Oasis_agent.name
                          | Seat_account _ -> "seat"
                        in
                        let label =
                          (match race_id with Some id -> id | None -> "race")
                          ^ "-" ^ Int.to_string i ^ "-" ^ safe_label name
                        in
                        (match
                           Oasis_git.create_worktree ~label ~base_ref:base
                             ~worktree_root:config.Oasis_config.worktree_root
                             ~source_repo:repo ~thread_id:workspace ()
                         with
                         | Error e ->
                             List.for_each acc ~fn:(fun (_, info) ->
                               ignore
                                 (Oasis_git.remove_worktree
                                    ~source_repo:info.Oasis_git.source_repo
                                    ~worktree_path:info.Oasis_git.worktree_path
                                    ~branch:info.Oasis_git.branch
                                    ~base_ref:info.Oasis_git.base_ref));
                             Error e
                         | Ok info -> create ((i, info) :: acc) rest)
                  in
                  (match create [] (List.enumerate seats) with
                   | Ok infos ->
                       race_infos := infos;
                       Ok ()
                   | Error e -> Error ("race worktree: " ^ e))
    in
    match shared with
    | Error e -> reject e
    | Ok shared -> (
      match race_setup with
      | Error e -> reject e
      | Ok () ->
    let n = List.length seats in
    let seat_limit = if seat_timeout_s > 0 then seat_timeout_s else default_seat_timeout_s in
    let seat_timeout_error = "超过席位时限（" ^ Int.to_string seat_limit ^ "s），不再等待" in
    let tokens = List.map seats ~fn:(fun (token, _) -> token) in
    (match shared with
     | Some dir ->
         broadcast_event state ~type_:"workspace" ~request_id
           ~data:(Json.obj [ ("id", Json.string workspace); ("dir", Json.string dir); ("explicit", Json.bool true) ])
     | None -> ());
    broadcast_event state ~type_:"committee_started" ~request_id
      ~data:(Json.obj [ ("members", Json.array (List.map tokens ~fn:Json.string)) ]);
    let parent = self () in
    let kids = ref [] in
    List.enumerate seats
    |> List.for_each ~fn:(fun (i, (_, seat)) ->
      emit_attempt_started state ~request_id ~account:(seat_label seat);
      let seat_dir =
        if race then
          List.find !race_infos ~fn:(fun (j, _) -> j = i)
          |> Option.map ~fn:(fun (_, info) -> info.Oasis_git.worktree_path)
        else None
      in
      let pid =
        spawn (fun () ->
          send parent
            (Committee_answer
               (i, call_seat state config ~workspace ?shared ?dir:seat_dir ~body seat));
          Ok ())
      in
      kids := (i, pid) :: !kids;
      ());
    let selector msg =
      match msg with
      | Committee_answer (i, r) -> Select (`Answer (i, r))
      | Task_cancel reason -> Select (`Cancel reason)
      | _ -> Skip
    in
    (* Cloudflare drops a request that sends nothing for about two minutes.
       A streamed committee writes a comment at least this often. The same
       wait also ends a seat that has used up [seat_limit]. *)
    let ping = ref (fun () -> ()) in
    let rec await ~selector ~deadline_ms =
      let left = deadline_ms - Oasis_signals.now_ms () in
      if left <= 0 then `Expired
      else
        let slice = if left >= 15000 then 15 else max 1 ((left + 999) / 1000) in
        try receive ~selector ~timeout:(Time.Duration.from_secs slice) ()
        with Receive_timeout ->
          let left = deadline_ms - Oasis_signals.now_ms () in
          if left <= 0 then `Expired
          else (
            !ping ();
            await ~selector ~deadline_ms)
    in
    let cancelled = ref None in
    let expire_remaining acc =
      List.enumerate seats
      |> List.fold_left ~init:acc ~fn:(fun acc (i, (_, seat)) ->
        if List.any acc ~fn:(fun (j, _) -> j = i) then acc
        else (
          (match List.find !kids ~fn:(fun (j, _) -> j = i) with
           | Some (_, pid) -> send pid (Task_cancel ("seat:" ^ Int.to_string seat_limit))
           | None -> ());
          let name = seat_label seat in
          emit_attempt_finished state ~request_id ~account:name ~status:None ~latency_ms:0 ~error:(Some seat_timeout_error);
          broadcast_event state ~type_:"committee_member" ~request_id
            ~data:(Json.obj [ ("account", Json.string name); ("ok", Json.bool false); ("error", Json.string seat_timeout_error) ]);
          (i, Error seat_timeout_error) :: acc))
    in
    let member_deadline = Oasis_signals.now_ms () + (seat_limit * 1000) in
    let rec collect acc remaining =
      if remaining = 0 then acc
      else
        match await ~selector ~deadline_ms:member_deadline with
        | `Expired -> expire_remaining acc
        | `Cancel reason ->
            List.for_each !kids ~fn:(fun (_, pid) -> send pid (Task_cancel reason));
            cancelled := Some reason;
            acc
        | `Answer (i, r) ->
            let _, seat = List.get_unchecked seats ~at:i in
            let name = seat_label seat in
            (
              match r with
              | Ok (text, latency_ms) ->
                  emit_attempt_finished state ~request_id ~account:name ~status:(Some 200) ~latency_ms ~error:None;
                  broadcast_event state ~type_:"committee_member" ~request_id
                    ~data:(Json.obj [ ("account", Json.string name); ("ok", Json.bool true); ("text", Json.string text); ("latency_ms", Json.int latency_ms) ])
              | Error e ->
                  emit_attempt_finished state ~request_id ~account:name ~status:None ~latency_ms:0 ~error:(Some e);
                  broadcast_event state ~type_:"committee_member" ~request_id
                    ~data:(Json.obj [ ("account", Json.string name); ("ok", Json.bool false); ("error", Json.string e) ])
            );
            collect ((i, r) :: acc) (remaining - 1)
    in
    let finish () =
    watch_task state ~request_id ();
    let results = collect [] n in
    let per_member =
      List.enumerate seats
      |> List.map ~fn:(fun (i, (_, seat)) ->
        let name = seat_label seat in
        ( name,
          List.find results ~fn:(fun (j, _) -> j = i)
          |> Option.map ~fn:(fun (_, r) -> r)
          |> Option.unwrap_or ~default:(Error "超时未作答") ))
    in
    let answered = List.filter_map per_member ~fn:(fun (name, r) -> match r with Ok (t, _) -> Some (name, t) | Error _ -> None) in
    let sections =
      List.map per_member ~fn:(fun (name, r) ->
        match r with
        | Ok (t, _) -> "## " ^ name ^ "\n\n" ^ t
        | Error e -> "## " ^ name ^ "\n\n（未能作答：" ^ Oasis_feed.error_text e ^ "）")
      |> String.concat "\n\n"
    in
    let members_json =
      Json.array
        (List.map per_member ~fn:(fun (name, r) ->
          Json.obj [ ("account", Json.string name); ("ok", Json.bool (match r with Ok _ -> true | Error _ -> false)) ]))
    in
    let race_seats =
      if not race then []
      else
        List.enumerate seats
        |> List.map ~fn:(fun (i, (_, seat)) ->
          let name =
            match seat with
            | Seat_agent a -> a.Oasis_agent.name
            | Seat_account a -> a.Oasis_config.name
          in
          let answer, status, error, latency =
            match List.find results ~fn:(fun (j, _) -> j = i) with
            | Some (_, Ok (t, lat)) -> (t, "ok", "", lat)
            | Some (_, Error e) -> ("", "error", e, 0)
            | None -> ("", "timeout", "超时未作答", 0)
          in
          let info =
            List.find !race_infos ~fn:(fun (j, _) -> j = i)
            |> Option.map ~fn:(fun (_, x) -> x)
          in
          {
            Oasis_thread.seat_name = name;
            worktree_path = (match info with Some x -> x.Oasis_git.worktree_path | None -> "");
            branch = (match info with Some x -> x.Oasis_git.branch | None -> "");
            base_ref = (match info with Some x -> x.Oasis_git.base_ref | None -> "");
            answer;
            status;
            error;
            latency_ms = latency;
          })
    in
    let race_footer = if race then race_note race_seats else "" in
    let race_record =
      match race_id with
      | Some id ->
          Some
            {
              Oasis_thread.race_id = id;
              request_id;
              prompt = Oasis_steps.clip (Oasis_feed.last_user_text body) 6000;
              source_repo =
                (match !race_infos with
                 | (_, info) :: _ -> info.Oasis_git.source_repo
                 | [] -> (match source_repo with Some repo -> repo | None -> ""));
              base_ref =
                (match !race_infos with (_, info) :: _ -> info.Oasis_git.base_ref | [] -> "");
              seats = race_seats;
              summary = "";
              created_ms = Oasis_signals.now_ms ();
            }
      | None -> None
    in
    let race_json_for = fun content ->
      match race_record with
      | Some r -> Oasis_thread.race_json { r with summary = Oasis_steps.clip content 8000 }
      | None -> Json.null
    in
    let cancelled_reply reason =
      unwatch_task state ~request_id;
      let text = cancel_text reason in
      emit_task_done ~cancelled:true ~error:text ~answer:sections state ~request_id ~chosen:None ~attempts:n ~ok:false;
      ( Net.Http.Status.from_int 499,
        Json.obj
          [
            ("error", Json.string (cancel_error reason));
            ("message", Json.string text);
            ("members", members_json);
            ("race", race_json_for text);
          ],
        text )
    in
    let (status, payload, text) =
    match answered with
    | _ when Option.is_some !cancelled -> cancelled_reply (Option.unwrap_or !cancelled ~default:"user")
    | [] ->
        unwatch_task state ~request_id;
        let msg = "委员会成员都没能作答" in
        emit_task_done ~error:msg state ~request_id ~chosen:None ~attempts:n ~ok:false;
        ( Net.Http.Status.BadGateway,
          Json.obj
            [
              ("error", Json.string msg);
              ("members", members_json);
              ("race", race_json_for msg);
            ],
          msg )
    | [ (only, _) ] ->
        unwatch_task state ~request_id;
        let content = "只有 " ^ only ^ " 给出了回答，无需汇总。\n\n" ^ sections ^ race_footer in
        emit_task_done ~answer:content state ~request_id ~chosen:(Some only) ~attempts:n ~ok:true;
        ( Net.Http.Status.Ok,
          completion_json ~request_id ~content
            [ ("oasis", Json.obj [ ("members", members_json); ("race", race_json_for content) ]) ],
          content )
    | _ ->
        let question = Oasis_feed.last_user_text body in
        let prompt = synthesis_prompt ~question answered in
        let task =
          { Oasis_router.category = "analysis"; model = None; est_in_tokens = String.length prompt / 3; est_out_tokens = 2048 }
        in
        let decision = Oasis_router.route_scored config (make_lookups state) ~goal task in
        emit_routed state ~request_id ~mode:"committee" decision;
        let candidates = match decision.Oasis_router.chosen with Some c -> c :: decision.Oasis_router.fallback_order | None -> [] in
        let synth_messages = Json.array [ Json.obj [ ("role", Json.string "user"); ("content", Json.string prompt) ] ] in
        let rec synthesize = function
          | [] -> None
          | name :: rest -> (
              emit_attempt_started state ~request_id ~account:name;
              match call_account state config ~name ~messages:synth_messages with
              | Ok (text, latency_ms) ->
                  emit_attempt_finished state ~request_id ~account:name ~status:(Some 200) ~latency_ms ~error:None;
                  Some (name, text)
              | Error e ->
                  emit_attempt_finished state ~request_id ~account:name ~status:None ~latency_ms:0 ~error:(Some e);
                  (* A seat limit stops this summary. It is not a user cancel,
                     and the next candidate would only hold the page again. *)
                  match cancel_reason_of e with
                  | Some reason when String.starts_with ~prefix:"seat:" reason -> None
                  | Some reason ->
                      cancelled := Some reason;
                      None
                  | None -> synthesize rest)
        in
        let parent = self () in
        let synth_pid =
          spawn (fun () ->
            send parent (Committee_synth (synthesize candidates));
            Ok ())
        in
        let synth_selector msg =
          match msg with
          | Committee_synth s -> Select (`Synth s)
          | Task_cancel reason -> Select (`Cancel reason)
          | _ -> Skip
        in
        let synth_expired = ref false in
        let summary =
          match await ~selector:synth_selector ~deadline_ms:(Oasis_signals.now_ms () + (seat_limit * 1000)) with
          | `Synth s -> s
          | `Expired ->
              send synth_pid (Task_cancel ("seat:" ^ Int.to_string seat_limit));
              synth_expired := true;
              None
          | `Cancel reason ->
              send synth_pid (Task_cancel reason);
              cancelled := Some reason;
              None
        in
        unwatch_task state ~request_id;
        match !cancelled with
        | Some reason -> cancelled_reply reason
        | None ->
        let (chosen, content) =
          match summary with
          | Some (s, text) -> (s, "## 汇总（" ^ s ^ "）\n\n" ^ text ^ "\n\n---\n\n" ^ sections ^ race_footer)
          | None ->
              let first = match answered with (name, _) :: _ -> name | [] -> "committee" in
              let lead =
                if !synth_expired then "（汇总超过席位时限，以下为各家原文）\n\n"
                else "（汇总失败：没有可用的汇总模型，以下为各家原文）\n\n"
              in
              (first, lead ^ sections ^ race_footer)
        in
        emit_task_done ~answer:content state ~request_id ~chosen:(Some chosen) ~attempts:(n + 1) ~ok:true;
        ( Net.Http.Status.Ok,
          completion_json ~request_id ~content
            [
              ( "oasis",
                Json.obj
                  [
                    ("members", members_json);
                    ("summarizer", Json.string chosen);
                    ("race", race_json_for content);
                  ] );
            ],
          content )
    in
    (match race_record with
     | Some r ->
         Oasis_thread.add_race state.threads ~id:workspace
           { r with summary = Oasis_steps.clip text 8000 };
         Oasis_thread.save state.threads ~path:(threads_file state)
     | None -> ());
    (status, payload, text)
    in
    let stream_on =
      Json.get_field "stream" body |> Option.and_then ~fn:Json.get_bool |> Option.unwrap_or ~default:false
    in
    if not stream_on then
      let (status, payload, _) = finish () in
      Trail.json ~status ctx payload
    else
      Trail.stream ctx (fun client_stream ->
        ping := (fun () -> ignore (write_stream client_stream ": ping\n\n"));
        let _ = write_stream client_stream ": ping\n\n" in
        let (_, _, text) = finish () in
        let _ = write_stream client_stream ("data: " ^ Json.to_string (delta_chunk_json text) ^ "\n\n") in
        let _ = write_stream client_stream "data: [DONE]\n\n" in
        Ok ())
  )
