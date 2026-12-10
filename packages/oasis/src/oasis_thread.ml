open Std
open Std.Collections

module Json = Std.Data.Json

(** Conversations: every request is one turn of a thread. A follow-up names
    its thread (X-Oasis-Thread) and Oasis supplies the earlier turns — as
    chat history for API accounts, as a native CLI session resume for the
    agent that ran before, or as a transcript for any other agent.
    Persisted to [threads.json] (newest [keep] threads). *)

let keep = 300

let max_answer = 20000

type turn = {
  request_id: string;
  prompt: string;
  answer: string;
  executor: string;
  mode: string;
  status: string;
  finished_ms: int;
  error: string;  (** failure text of the last attempt *)
  quota_until_ms: int;  (** when a quota-limited agent can run again; 0 = none *)
  quota_known: bool;  (** the CLI printed a reset time we could parse *)
}

type review_comment = {
  review_id: string;
  path: string;
  line: int;
  side: string;  (** "new" (the diff's right side) or "old" *)
  body: string;
  created_ms: int;
  resolved: bool;
}

(** A question an agent asked the user. The gate is durable: it survives a
    gateway restart, the first answer wins, and an answer either reaches the
    live agent's inbox or starts a follow-up turn on the same thread. *)
type gate = {
  gate_id: string;
  question: string;
  options: string list;
  answer: string;
  asked_by: string;
  request_id: string;
  created_ms: int;
  answered_ms: int;
  status: string;  (** "open" | "answered" | "cancelled" *)
  resume_pending: bool;  (** answered while a turn was running *)
}

(** A tool call waiting for a human decision. Unlike a gate, the agent process
    is still alive and blocked inside the MCP [oasis_approve] call. The first
    decision wins; a timeout or gateway restart denies it. [input] is the
    tool's JSON arguments, clipped so threads.json stays small. *)
type approval = {
  approval_id: string;
  tool: string;
  input: string;
  summary: string;
  agent: string;
  request_id: string;
  created_ms: int;
  expires_ms: int;
  status: string;  (** "open" | "allowed" | "denied" | "expired" | "cancelled" *)
  decided_ms: int;
  reason: string;
  decided_by: string;  (** "user" | "timeout" | "restart" | "turn-end" *)
}

(** A follow-up that arrived while the thread was busy. [body] is the original
    request JSON; [headers] are the routing hints needed to replay it. *)
type queued_message = {
  queue_id: string;
  prompt: string;
  body: string;
  headers: (string * string) list;
  created_ms: int;
}

(** One seat of a race: an agent, its own worktree and branch, the answer it
    wrote, and how it ended. Diffs are generated on demand from [worktree_path]
    and [base_ref] so threads.json does not carry megabytes of patch text. *)
type race_seat = {
  seat_name: string;
  worktree_path: string;
  branch: string;
  base_ref: string;
  answer: string;
  status: string;  (** "ok" | "error" | "timeout" *)
  error: string;
  latency_ms: int;
}

(** The same prompt sent to 2–3 agents, each in its own worktree. Nothing is
    merged automatically; the user compares the seats and decides. *)
type race = {
  race_id: string;
  request_id: string;
  prompt: string;
  source_repo: string;  (** repository the seats were branched from *)
  base_ref: string;
  seats: race_seat list;
  summary: string;
  created_ms: int;
}

let max_queue = 10

let max_queued_body = 64 * 1024

let max_races = 10

let max_race_answer = 8000

let max_approvals = 20

let max_approval_input = 8000

type thread = {
  id: string;
  title: string;
  created_ms: int;
  updated_ms: int;
  turns: turn list;  (** oldest first *)
  sessions: (string * string) list;  (** agent name -> CLI session id *)
  members: string list;  (** committee members of the last committee turn *)
  workspace: string;  (** workspace id once an agent ran here; "" = none yet *)
  workdir: string;  (** explicit directory for later agent turns; "" = the workspace id *)
  source_repo: string;  (** git repository this thread is bound to; "" = none *)
  worktree_path: string;  (** worktree used by this thread; "" = none *)
  branch: string;  (** oasis/<thread-id> when a worktree exists *)
  base_ref: string;  (** commit the worktree was created from, not a branch name *)
  repo_rules: Oasis_repo.t;  (** oasis.yaml read from [repo_commit] *)
  repo_commit: string;  (** base commit the rules were read from; "" = none *)
  setup_status: string;  (** "none" | "pending" | "running" | "ok" | "failed" *)
  setup_output: string;  (** clipped stdout/stderr of the setup hook *)
  setup_finished_ms: int;
  reviews: review_comment list;  (** line comments, oldest first *)
  approvals: approval list;  (** tool approvals, oldest first, capped *)
  gates: gate list;  (** questions waiting for the user, oldest first *)
  queue: queued_message list;  (** follow-ups waiting for a free turn, oldest first *)
  races: race list;  (** race comparisons, oldest first, capped *)
}

type t = (string, thread) ConcurrentHashMap.t

let create = fun () : t -> ConcurrentHashMap.with_capacity ~size:64

let now_ms = Oasis_signals.now_ms

let new_id = fun () ->
  let pick bound = match Random.int bound with Ok v -> v | Error _ -> 0 in
  "th-" ^ Int.to_string (pick 1000000000)

let get = fun (t : t) id -> ConcurrentHashMap.get t ~key:id

let update = fun (t : t) ~id ~fn ->
  ConcurrentHashMap.compute t ~key:id ~fn:(fun cur ->
    match cur with
    | None -> ConcurrentHashMap.Abort ()
    | Some th -> ConcurrentHashMap.Insert ({ (fn th) with updated_ms = now_ms () }, ()))

(** Creates the thread on its first turn; later turns keep the first title. *)
let ensure = fun (t : t) ~id ~title ->
  ConcurrentHashMap.compute t ~key:id ~fn:(fun cur ->
    match cur with
    | Some _ -> ConcurrentHashMap.Abort ()
    | None ->
        let now = now_ms () in
        ConcurrentHashMap.Insert
          ({
             id;
             title;
             created_ms = now;
             updated_ms = now;
             turns = [];
             sessions = [];
             members = [];
             workspace = "";
             workdir = "";
             source_repo = "";
             worktree_path = "";
             branch = "";
             base_ref = "";
             repo_rules = Oasis_repo.empty;
             repo_commit = "";
             setup_status = "none";
             setup_output = "";
             setup_finished_ms = 0;
             reviews = [];
             approvals = [];
             gates = [];
             queue = [];
             races = [];
           }, ()))

let append_turn = fun (t : t) ~id (turn : turn) ->
  let turn = { turn with answer = Oasis_steps.clip turn.answer max_answer } in
  update t ~id ~fn:(fun th ->
    let others = List.filter th.turns ~fn:(fun x -> not (String.equal x.request_id turn.request_id)) in
    { th with turns = others @ [ turn ] })

(** Marks turns that were still running when the gateway stopped; their
    agents were killed with it. Returns how many. *)
let mark_interrupted = fun (t : t) ->
  let n = ref 0 in
  ConcurrentHashMap.values t
  |> List.for_each ~fn:(fun th ->
    if List.any th.turns ~fn:(fun (x : turn) -> String.equal x.status "running") then
      update t ~id:th.id ~fn:(fun th ->
        {
          th with
          turns =
            List.map th.turns ~fn:(fun (x : turn) ->
              if String.equal x.status "running" then (
                n := !n + 1;
                { x with status = "interrupted" })
              else x);
        }));
  !n

let update_turn = fun (t : t) ~id ~request_id ~fn ->
  update t ~id ~fn:(fun th ->
    { th with turns = List.map th.turns ~fn:(fun (x : turn) -> if String.equal x.request_id request_id then fn x else x) })

let remove = fun (t : t) ~id -> Option.is_some (ConcurrentHashMap.remove t ~key:id)

let set_session = fun (t : t) ~id ~agent ~session ->
  update t ~id ~fn:(fun th ->
    { th with sessions = (agent, session) :: List.filter th.sessions ~fn:(fun (a, _) -> not (String.equal a agent)) })

let set_members = fun (t : t) ~id ~members -> update t ~id ~fn:(fun th -> { th with members })

let set_workspace = fun (t : t) ~id ~workspace -> update t ~id ~fn:(fun th -> { th with workspace })

let set_workdir = fun (t : t) ~id ~workdir -> update t ~id ~fn:(fun th -> { th with workdir })

let set_git = fun (t : t) ~id ~source_repo ~worktree_path ~branch ~base_ref ->
  update t ~id ~fn:(fun th -> { th with source_repo; worktree_path; branch; base_ref })

let set_repo = fun (t : t) ~id ~rules ~commit ~setup_status ->
  update t ~id ~fn:(fun th ->
    { th with repo_rules = rules; repo_commit = commit; setup_status })

let begin_setup = fun (t : t) ~id ->
  update t ~id ~fn:(fun th ->
    { th with setup_status = "running"; setup_output = ""; setup_finished_ms = 0 })

let finish_setup = fun (t : t) ~id ~status ~output ->
  update t ~id ~fn:(fun th ->
    {
      th with
      setup_status = status;
      setup_output = Oasis_steps.clip output 32768;
      setup_finished_ms = now_ms ();
    })

let new_race_id = fun () ->
  let pick bound = match Random.int bound with Ok v -> v | Error _ -> 0 in
  "race-" ^ Int.to_string (now_ms ()) ^ "-" ^ Int.to_string (pick 1000000)

let add_race = fun (t : t) ~id (race : race) ->
  let race =
    { race with seats = List.map race.seats ~fn:(fun s -> { s with answer = Oasis_steps.clip s.answer max_race_answer }) }
  in
  update t ~id ~fn:(fun th ->
    let races = th.races @ [ race ] in
    let races =
      if List.length races > max_races then
        List.rev races |> List.take ~len:max_races |> List.rev
      else races
    in
    { th with races })

let find_race = fun (th : thread) ~race_id ->
  List.find th.races ~fn:(fun r -> String.equal r.race_id race_id)

let latest_race = fun (th : thread) -> List.head (List.rev th.races)

let add_reviews = fun (t : t) ~id comments ->
  update t ~id ~fn:(fun th ->
    let existing = List.map th.reviews ~fn:(fun r -> r.review_id) in
    let added =
      List.enumerate comments
      |> List.map ~fn:(fun (i, (path, line, side, body)) ->
             let base = "rv-" ^ Int.to_string (now_ms ()) ^ "-" ^ Int.to_string (List.length existing + i + 1) in
             let rec fresh n =
               let candidate = if n = 0 then base else base ^ "-" ^ Int.to_string n in
               if List.any existing ~fn:(String.equal candidate) then fresh (n + 1) else candidate
             in
             {
               review_id = fresh 0;
               path;
               line;
               side;
               body;
               created_ms = now_ms ();
               resolved = false;
             })
    in
    { th with reviews = th.reviews @ added })

let resolve_reviews = fun (t : t) ~id ~review_ids ->
  update t ~id ~fn:(fun th ->
    { th with reviews = List.map th.reviews ~fn:(fun r -> if List.any review_ids ~fn:(String.equal r.review_id) then { r with resolved = true } else r) })

let has_running_turn = fun (th : thread) ->
  List.any th.turns ~fn:(fun (x : turn) -> String.equal x.status "running")

(** A quota-limited turn whose reset time has passed. The scheduler claims it
    exactly once before starting the continuation. *)
let pending_quota_resume = fun (th : thread) ~now_ms ->
  match List.head (List.rev th.turns) with
  | Some x ->
      String.equal x.status "failed"
      && x.quota_until_ms > 0
      && x.quota_until_ms <= now_ms
      && x.quota_known
      && not (String.is_empty x.executor)
  | None -> false

let claim_quota_resume = fun (t : t) ~id ~now_ms ->
  let out = ref None in
  update t ~id ~fn:(fun th ->
    match List.rev th.turns with
    | x :: rest
      when String.equal x.status "failed"
           && x.quota_until_ms > 0
           && x.quota_until_ms <= now_ms
           && x.quota_known
           && not (String.is_empty x.executor) ->
        out := Some { x with quota_until_ms = 0 };
        { th with turns = List.rev ({ x with quota_until_ms = 0 } :: rest) }
    | _ -> th);
  !out

(** Manual unpark: make a pending quota continuation eligible now. *)
let expedite_quota = fun (t : t) ~id ~agent ->
  update t ~id ~fn:(fun th ->
    match List.rev th.turns with
    | x :: rest
      when String.equal x.executor agent
           && String.equal x.status "failed"
           && x.quota_until_ms > 0 ->
        { th with turns = List.rev ({ x with quota_until_ms = now_ms (); quota_known = true } :: rest) }
    | _ -> th)

(** Workspace for the next agent turn. Threads whose agents already ran
    before workspaces existed keep running where their CLI sessions live. *)
let workspace_for = fun (th : thread option) ~id ->
  match th with
  | Some th when String.is_empty th.workspace && not (List.is_empty th.sessions) -> None
  | Some th when not (String.is_empty th.workspace) -> Some th.workspace
  | _ -> Some id

let session_of = fun (th : thread) ~agent ->
  List.find th.sessions ~fn:(fun (a, _) -> String.equal a agent) |> Option.map ~fn:(fun (_, s) -> s)

let last_turn = fun (th : thread) -> List.head (List.rev th.turns)

(* ---------- gates and queue ---------- *)

let new_gate_id = fun () ->
  let pick bound = match Random.int bound with Ok v -> v | Error _ -> 0 in
  "gt-" ^ Int.to_string (now_ms ()) ^ "-" ^ Int.to_string (pick 1000000)

let new_queue_id = fun () ->
  let pick bound = match Random.int bound with Ok v -> v | Error _ -> 0 in
  "q-" ^ Int.to_string (now_ms ()) ^ "-" ^ Int.to_string (pick 1000000)

let new_approval_id = fun () ->
  let pick bound = match Random.int bound with Ok v -> v | Error _ -> 0 in
  "ap-" ^ Int.to_string (now_ms ()) ^ "-" ^ Int.to_string (pick 1000000)

let open_approvals = fun (th : thread) ->
  List.filter th.approvals ~fn:(fun (a : approval) -> String.equal a.status "open")

let has_open_approval = fun (th : thread) -> not (List.is_empty (open_approvals th))

let pending_approval = fun (th : thread) -> List.head (open_approvals th)

let find_approval = fun (th : thread) ~approval_id ->
  List.find th.approvals ~fn:(fun (a : approval) -> String.equal a.approval_id approval_id)

let add_approval = fun (t : t) ~id ~tool ~input ~summary ~agent ~request_id ~expires_ms ->
  let approval_id = new_approval_id () in
  update t ~id ~fn:(fun th ->
    let approvals = th.approvals @ [
      {
        approval_id;
        tool = Oasis_steps.clip tool 200;
        input = Oasis_steps.clip input max_approval_input;
        summary = Oasis_steps.clip summary 1000;
        agent;
        request_id;
        created_ms = now_ms ();
        expires_ms;
        status = "open";
        decided_ms = 0;
        reason = "";
        decided_by = "";
      };
    ] in
    let approvals =
      if List.length approvals > max_approvals then
        List.rev approvals |> List.take ~len:max_approvals |> List.rev
      else approvals
    in
    { th with approvals });
  approval_id

type approval_result =
  | Approval_decided of approval
  | Approval_already_decided of approval
  | Approval_missing

(** First decision wins. [decision] is "allow" or "deny". *)
let decide_approval = fun (t : t) ~id ~approval_id ~decision ~reason ~decided_by ->
  let result = ref Approval_missing in
  update t ~id ~fn:(fun th ->
    match find_approval th ~approval_id with
    | None -> th
    | Some (a : approval) when not (String.equal a.status "open") ->
        result := Approval_already_decided a;
        th
    | Some (a : approval) ->
        let status = if String.equal decision "allow" then "allowed" else "denied" in
        let decided =
          {
            a with
            status;
            decided_ms = now_ms ();
            reason = Oasis_steps.clip reason 2000;
            decided_by;
          }
        in
        result := Approval_decided decided;
        {
          th with
          approvals =
            List.map th.approvals ~fn:(fun (x : approval) ->
              if String.equal x.approval_id approval_id then decided else x);
        });
  !result

let expire_approval = fun (t : t) ~id ~approval_id ~reason ->
  let changed = ref false in
  update t ~id ~fn:(fun th ->
    match find_approval th ~approval_id with
    | Some (a : approval) when String.equal a.status "open" ->
        changed := true;
        {
          th with
          approvals =
            List.map th.approvals ~fn:(fun (x : approval) ->
              if String.equal x.approval_id approval_id then
                {
                  x with
                  status = "expired";
                  decided_ms = now_ms ();
                  reason;
                  decided_by = "timeout";
                }
              else x);
        }
    | _ -> th);
  !changed

(** The turn ended (cancel, crash, or normal finish) while an approval was
    still open; no process is left to consume a decision. *)
let cancel_open_approvals = fun (t : t) ~id ~reason ->
  let n = ref 0 in
  update t ~id ~fn:(fun th ->
    if not (has_open_approval th) then th
    else
      {
        th with
        approvals =
          List.map th.approvals ~fn:(fun (a : approval) ->
            if String.equal a.status "open" then (
              n := !n + 1;
              {
                a with
                status = "cancelled";
                decided_ms = now_ms ();
                reason;
                decided_by = "turn-end";
              })
            else a);
      });
  !n

(** A gateway restart killed every blocked agent, so no open approval can
    still be answered. Mark them expired and report how many changed. *)
let expire_open_approvals = fun (t : t) ->
  let n = ref 0 in
  ConcurrentHashMap.values t
  |> List.for_each ~fn:(fun th ->
         if has_open_approval th then
           update t ~id:th.id ~fn:(fun th ->
             {
               th with
               approvals =
                 List.map th.approvals ~fn:(fun (a : approval) ->
                   if String.equal a.status "open" then (
                     n := !n + 1;
                     {
                       a with
                       status = "expired";
                       decided_ms = now_ms ();
                       reason = "网关重启，等待批准的 agent 进程已结束";
                       decided_by = "restart";
                     })
                   else a);
             }));
  !n

let open_gates = fun (th : thread) ->
  List.filter th.gates ~fn:(fun (g : gate) -> String.equal g.status "open")

let has_open_gate = fun (th : thread) -> not (List.is_empty (open_gates th))

(** The newest answered gate that still needs a follow-up turn after the
    running turn ended. *)
let pending_gate = fun (th : thread) ->
  List.rev th.gates
  |> List.find ~fn:(fun (g : gate) -> String.equal g.status "answered" && g.resume_pending)

let find_gate = fun (th : thread) ~gate_id ->
  List.find th.gates ~fn:(fun (g : gate) -> String.equal g.gate_id gate_id)

let add_gate = fun (t : t) ~id ~question ~options ~asked_by ~request_id ->
  let gate_id = new_gate_id () in
  update t ~id ~fn:(fun th ->
    {
      th with
      gates =
        th.gates
        @ [
            {
              gate_id;
              question = Oasis_steps.clip question 8000;
              options = List.take options ~len:8;
              answer = "";
              asked_by;
              request_id;
              created_ms = now_ms ();
              answered_ms = 0;
              status = "open";
              resume_pending = false;
            };
          ];
    });
  gate_id

type answer_result =
  | Gate_answered of gate
  | Gate_already_answered of gate
  | Gate_missing

(** First answer wins. [resume_pending] is set when a turn is still running:
    the answer is also delivered to the live agent's inbox, and the scheduler
    starts a follow-up turn if the process ends without consuming it. *)
let answer_gate = fun (t : t) ~id ~gate_id ~answer ->
  let result = ref Gate_missing in
  update t ~id ~fn:(fun th ->
    match find_gate th ~gate_id with
    | None -> th
    | Some (g : gate) when not (String.equal g.status "open") ->
        result := Gate_already_answered g;
        th
    | Some (g : gate) ->
        let answered =
          {
            g with
            answer = Oasis_steps.clip answer 8000;
            answered_ms = now_ms ();
            status = "answered";
            resume_pending = has_running_turn th;
          }
        in
        result := Gate_answered answered;
        {
          th with
          gates =
            List.map th.gates ~fn:(fun (x : gate) ->
              if String.equal x.gate_id gate_id then answered else x);
        });
  !result

let cancel_gate = fun (t : t) ~id ~gate_id ->
  let result = ref false in
  update t ~id ~fn:(fun th ->
    match find_gate th ~gate_id with
    | Some (g : gate) when String.equal g.status "open" ->
        result := true;
        {
          th with
          gates =
            List.map th.gates ~fn:(fun (x : gate) ->
              if String.equal x.gate_id gate_id then
                { x with status = "cancelled"; answered_ms = now_ms (); resume_pending = false }
              else x);
        }
    | _ -> th);
  !result

let clear_gate_resume = fun (t : t) ~id ~gate_id ->
  update t ~id ~fn:(fun th ->
    {
      th with
      gates =
        List.map th.gates ~fn:(fun (g : gate) ->
          if String.equal g.gate_id gate_id then { g with resume_pending = false } else g);
    })

(** Queues a follow-up. Returns [Error] when the thread is full or the body
    is too large; the caller turns that into a 429/400. *)
let enqueue = fun (t : t) ~id ~prompt ~body ~headers ->
  let queue_id = new_queue_id () in
  let result = ref (Error "队列已满（最多 10 条），等当前轮结束后再发") in
  if String.is_empty body then Error "请求体为空，无法排队"
  else if String.length body > max_queued_body then
    Error ("消息太大（上限 " ^ Int.to_string (max_queued_body / 1024) ^ " KB）")
  else (
    update t ~id ~fn:(fun th ->
      if List.length th.queue >= max_queue then th
      else (
        result := Ok queue_id;
        {
          th with
          queue =
            th.queue
            @ [
                {
                  queue_id;
                  prompt = Oasis_steps.clip prompt 4000;
                  body;
                  headers;
                  created_ms = now_ms ();
                };
              ];
        }));
    !result)

(** Removes and returns the oldest queued follow-up. *)
let pop_queue = fun (t : t) ~id ->
  let out = ref None in
  update t ~id ~fn:(fun th ->
    match th.queue with
    | [] -> th
    | q :: rest ->
        out := Some q;
        { th with queue = rest });
  !out

let remove_queued = fun (t : t) ~id ~queue_id ->
  let removed = ref false in
  update t ~id ~fn:(fun th ->
    let kept =
      List.filter th.queue ~fn:(fun q ->
        if String.equal q.queue_id queue_id then (
          removed := true;
          false)
        else true)
    in
    { th with queue = kept });
  !removed

let queue_len = fun (th : thread) -> List.length th.queue

(** The one status the dashboard, the iOS app and the scheduler share. A
    blocked approval is reported before [running]: the agent process is
    alive, but the thing the user must do is approve or deny. *)
let state_of = fun (th : thread) ->
  if has_open_approval th then "waiting_approval"
  else if has_running_turn th then "running"
  else if has_open_gate th then "waiting_input"
  else if Option.is_some (pending_gate th) || not (List.is_empty th.queue) then "queued"
  else
    match last_turn th with
    | Some x -> (
        match x.status with
        | "running" -> "running"
        | "ok" -> "done"
        | "failed" -> "failed"
        | "cancelled" -> "cancelled"
        | "interrupted" -> "interrupted"
        | "waiting_input" -> "waiting_input"
        | "waiting_approval" -> "waiting_approval"
        | _ -> "done")
    | None -> "idle"

(** The thread an agent is most likely asking from: a running turn first,
    then its most recent finished turn within an hour. *)
let find_active_for_agent = fun (t : t) ~agent ~within_ms ->
  let recent = now_ms () - within_ms in
  let matches (th : thread) =
    match last_turn th with
    | Some x when String.equal x.executor agent ->
        has_running_turn th || x.finished_ms >= recent || th.updated_ms >= recent
    | _ -> false
  in
  ConcurrentHashMap.values t
  |> List.filter ~fn:matches
  |> List.sort ~compare:(fun a b ->
         let rank (th : thread) = if has_running_turn th then 1 else 0 in
         match Int.compare (rank b) (rank a) with
         | Order.EQ -> Int.compare b.updated_ms a.updated_ms
         | o -> o)
  |> List.head

(** Earlier turns that carry content, newest kept first when [max_chars]
    runs out; returned oldest first. *)
let history = fun ?(max_chars = 60000) (th : thread) ->
  let rec take acc used = function
    | [] -> acc
    | (x : turn) :: rest ->
        let size = String.length x.prompt + String.length x.answer in
        if used + size > max_chars && not (List.is_empty acc) then acc else take (x :: acc) (used + size) rest
  in
  List.rev th.turns
  |> List.filter ~fn:(fun (x : turn) -> not (String.is_empty (String.trim x.prompt)))
  |> take [] 0

(** OpenAI-style messages for the earlier turns. An unfinished turn keeps its
    partial answer, marked, so the model knows where it stopped. *)
let history_messages = fun ?max_chars (th : thread) ->
  history ?max_chars th
  |> List.map ~fn:(fun (x : turn) ->
    let msg role content = Json.obj [ ("role", Json.string role); ("content", Json.string content) ] in
    let answer =
      if String.equal x.status "ok" then x.answer
      else if String.is_empty (String.trim x.answer) then "（上一轮未完成，没有输出）"
      else x.answer ^ "\n\n（上一轮未完成，到此中断）"
    in
    [ msg "user" x.prompt; msg "assistant" answer ])
  |> List.concat

(* ---------- json ---------- *)

let turn_json = fun (x : turn) ->
  Json.obj
    [
      ("request_id", Json.string x.request_id);
      ("prompt", Json.string x.prompt);
      ("answer", Json.string x.answer);
      ("executor", Json.string x.executor);
      ("mode", Json.string x.mode);
      ("status", Json.string x.status);
      ("finished_ms", Json.int x.finished_ms);
      ("error", Json.string x.error);
      ("quota_until_ms", Json.int x.quota_until_ms);
      ("quota_known", Json.bool x.quota_known);
    ]

let review_json = fun (r : review_comment) ->
  Json.obj
    [
      ("id", Json.string r.review_id);
      ("path", Json.string r.path);
      ("line", Json.int r.line);
      ("side", Json.string r.side);
      ("body", Json.string r.body);
      ("created_ms", Json.int r.created_ms);
      ("resolved", Json.bool r.resolved);
    ]

let reviews_json = fun (th : thread) -> Json.array (List.map th.reviews ~fn:review_json)

let gate_json = fun (g : gate) ->
  Json.obj
    [
      ("id", Json.string g.gate_id);
      ("question", Json.string g.question);
      ("options", Json.array (List.map g.options ~fn:Json.string));
      ("answer", Json.string g.answer);
      ("asked_by", Json.string g.asked_by);
      ("request_id", Json.string g.request_id);
      ("created_ms", Json.int g.created_ms);
      ("answered_ms", Json.int g.answered_ms);
      ("status", Json.string g.status);
      ("resume_pending", Json.bool g.resume_pending);
    ]

let gates_json = fun (th : thread) -> Json.array (List.map th.gates ~fn:gate_json)

let approval_json = fun (a : approval) ->
  Json.obj
    [
      ("id", Json.string a.approval_id);
      ("tool", Json.string a.tool);
      ("input", Json.string a.input);
      ("summary", Json.string a.summary);
      ("agent", Json.string a.agent);
      ("request_id", Json.string a.request_id);
      ("created_ms", Json.int a.created_ms);
      ("expires_ms", Json.int a.expires_ms);
      ("status", Json.string a.status);
      ("decided_ms", Json.int a.decided_ms);
      ("reason", Json.string a.reason);
      ("decided_by", Json.string a.decided_by);
    ]

let approvals_json = fun (th : thread) -> Json.array (List.map th.approvals ~fn:approval_json)

let queued_json = fun (q : queued_message) ->
  Json.obj
    [
      ("id", Json.string q.queue_id);
      ("prompt", Json.string q.prompt);
      ("body", Json.string q.body);
      ("headers", Json.obj (List.map q.headers ~fn:(fun (k, v) -> (k, Json.string v))));
      ("created_ms", Json.int q.created_ms);
    ]

let queue_json = fun (th : thread) -> Json.array (List.map th.queue ~fn:queued_json)

let race_seat_json = fun (s : race_seat) ->
  Json.obj
    [
      ("seat", Json.string s.seat_name);
      ("worktree", Json.string s.worktree_path);
      ("branch", Json.string s.branch);
      ("base_ref", Json.string s.base_ref);
      ("answer", Json.string s.answer);
      ("status", Json.string s.status);
      ("error", Json.string s.error);
      ("latency_ms", Json.int s.latency_ms);
    ]

let race_json = fun (r : race) ->
  Json.obj
    [
      ("id", Json.string r.race_id);
      ("request_id", Json.string r.request_id);
      ("prompt", Json.string r.prompt);
      ("source_repo", Json.string r.source_repo);
      ("base_ref", Json.string r.base_ref);
      ("seats", Json.array (List.map r.seats ~fn:race_seat_json));
      ("summary", Json.string r.summary);
      ("created_ms", Json.int r.created_ms);
    ]

(** Compact form for /api/threads: no answers or patch text. *)
let race_summary_json = fun (r : race) ->
  Json.obj
    [
      ("id", Json.string r.race_id);
      ("request_id", Json.string r.request_id);
      ("source_repo", Json.string r.source_repo);
      ("base_ref", Json.string r.base_ref);
      ("created_ms", Json.int r.created_ms);
      ( "seats",
        Json.array
          (List.map r.seats ~fn:(fun s ->
               Json.obj
                 [
                   ("seat", Json.string s.seat_name);
                   ("branch", Json.string s.branch);
                   ("status", Json.string s.status);
                 ])) );
    ]

let races_json = fun (th : thread) -> Json.array (List.map th.races ~fn:race_json)

let thread_json = fun ~mask_repo_env (th : thread) ->
  Json.obj
    [
      ("id", Json.string th.id);
      ("title", Json.string th.title);
      ("created_ms", Json.int th.created_ms);
      ("updated_ms", Json.int th.updated_ms);
      ("state", Json.string (state_of th));
      ("turns", Json.array (List.map th.turns ~fn:turn_json));
      ("sessions", Json.obj (List.map th.sessions ~fn:(fun (a, s) -> (a, Json.string s))));
      ("members", Json.array (List.map th.members ~fn:Json.string));
      ("workspace", Json.string th.workspace);
      ("workdir", Json.string th.workdir);
      ("source_repo", Json.string th.source_repo);
      ("worktree_path", Json.string th.worktree_path);
      ("branch", Json.string th.branch);
      ("base_ref", Json.string th.base_ref);
      ( "repo_rules",
        if mask_repo_env then Oasis_repo.to_json th.repo_rules
        else Oasis_repo.to_storage_json th.repo_rules );
      ("repo_commit", Json.string th.repo_commit);
      ("setup_status", Json.string th.setup_status);
      ("setup_output", Json.string th.setup_output);
      ("setup_finished_ms", Json.int th.setup_finished_ms);
      ("reviews", reviews_json th);
      ("approvals", approvals_json th);
      ("gates", gates_json th);
      ("queue", queue_json th);
      ("races", races_json th);
    ]

let to_json = fun (th : thread) -> thread_json ~mask_repo_env:true th

let to_storage_json = fun (th : thread) -> thread_json ~mask_repo_env:false th

let summary_json = fun (th : thread) ->
  let last = last_turn th in
  Json.obj
    [
      ("id", Json.string th.id);
      ("title", Json.string th.title);
      ("updated_ms", Json.int th.updated_ms);
      ("turns", Json.int (List.length th.turns));
      ("status", Json.string (match last with Some x -> x.status | None -> "running"));
      ("state", Json.string (state_of th));
      ("executor", Json.string (match last with Some x -> x.executor | None -> ""));
      ("mode", Json.string (match last with Some x -> x.mode | None -> ""));
      ("last_request_id", Json.string (match last with Some x -> x.request_id | None -> ""));
      ("needs", Json.int (List.length (open_gates th) + List.length (open_approvals th)));
      ("queued", Json.int (queue_len th));
      ("gate", match open_gates th with g :: _ -> gate_json g | [] -> Json.null);
      ("approval", match pending_approval th with Some a -> approval_json a | None -> Json.null);
      ("race", match latest_race th with Some r -> race_summary_json r | None -> Json.null);
      ("setup", Json.string th.setup_status);
      ( "quota",
        match last with
        | Some x when x.quota_until_ms > 0 ->
            Json.obj
              [
                ("until_ms", Json.int x.quota_until_ms);
                ("known", Json.bool x.quota_known);
                ("agent", Json.string x.executor);
              ]
        | _ -> Json.null );
    ]

let recent = fun (t : t) ~limit ->
  ConcurrentHashMap.values t
  |> List.sort ~compare:(fun a b -> Int.compare b.updated_ms a.updated_ms)
  |> List.take ~len:limit

let s = fun j k -> Json.get_field k j |> Option.and_then ~fn:Json.get_string |> Option.unwrap_or ~default:""

let i = fun j k -> Json.get_field k j |> Option.and_then ~fn:Json.get_int |> Option.unwrap_or ~default:0

let of_json = fun (j : Json.t) ->
  let id = s j "id" in
  if String.is_empty id then None
  else
    Some
      {
        id;
        title = s j "title";
        created_ms = i j "created_ms";
        updated_ms = i j "updated_ms";
        turns =
          Json.get_field "turns" j |> Option.and_then ~fn:Json.get_array |> Option.unwrap_or ~default:[]
          |> List.map ~fn:(fun x ->
            {
              request_id = s x "request_id";
              prompt = s x "prompt";
              answer = s x "answer";
              executor = s x "executor";
              mode = s x "mode";
              status = s x "status";
              finished_ms = i x "finished_ms";
              error = s x "error";
              quota_until_ms = i x "quota_until_ms";
              quota_known =
                Json.get_field "quota_known" x |> Option.and_then ~fn:Json.get_bool
                |> Option.unwrap_or ~default:false;
            });
        sessions =
          Json.get_field "sessions" j |> Option.and_then ~fn:Json.get_object |> Option.unwrap_or ~default:[]
          |> List.filter_map ~fn:(fun (a, v) -> Json.get_string v |> Option.map ~fn:(fun sid -> (a, sid)));
        members =
          Json.get_field "members" j |> Option.and_then ~fn:Json.get_array |> Option.unwrap_or ~default:[]
          |> List.filter_map ~fn:Json.get_string;
        workspace = s j "workspace";
        workdir = s j "workdir";
        source_repo = s j "source_repo";
        worktree_path = s j "worktree_path";
        branch = s j "branch";
        base_ref = s j "base_ref";
        repo_rules =
          (match Json.get_field "repo_rules" j with
           | Some r -> Oasis_repo.of_json r
           | None -> Oasis_repo.empty);
        repo_commit = s j "repo_commit";
        setup_status = (let v = s j "setup_status" in if String.is_empty v then "none" else v);
        setup_output = s j "setup_output";
        setup_finished_ms = i j "setup_finished_ms";
        reviews =
          Json.get_field "reviews" j |> Option.and_then ~fn:Json.get_array |> Option.unwrap_or ~default:[]
          |> List.map ~fn:(fun r ->
            {
              review_id = s r "id";
              path = s r "path";
              line = i r "line";
              side = (let v = s r "side" in if String.is_empty v then "new" else v);
              body = s r "body";
              created_ms = i r "created_ms";
              resolved =
                Json.get_field "resolved" r |> Option.and_then ~fn:Json.get_bool
                |> Option.unwrap_or ~default:false;
            });
        approvals =
          Json.get_field "approvals" j |> Option.and_then ~fn:Json.get_array |> Option.unwrap_or ~default:[]
          |> List.map ~fn:(fun a ->
            {
              approval_id = s a "id";
              tool = s a "tool";
              input = s a "input";
              summary = s a "summary";
              agent = s a "agent";
              request_id = s a "request_id";
              created_ms = i a "created_ms";
              expires_ms = i a "expires_ms";
              status = (let v = s a "status" in if String.is_empty v then "open" else v);
              decided_ms = i a "decided_ms";
              reason = s a "reason";
              decided_by = s a "decided_by";
            });
        gates =
          Json.get_field "gates" j |> Option.and_then ~fn:Json.get_array |> Option.unwrap_or ~default:[]
          |> List.map ~fn:(fun g ->
            {
              gate_id = s g "id";
              question = s g "question";
              options =
                Json.get_field "options" g |> Option.and_then ~fn:Json.get_array
                |> Option.unwrap_or ~default:[] |> List.filter_map ~fn:Json.get_string;
              answer = s g "answer";
              asked_by = s g "asked_by";
              request_id = s g "request_id";
              created_ms = i g "created_ms";
              answered_ms = i g "answered_ms";
              status = (let v = s g "status" in if String.is_empty v then "open" else v);
              resume_pending =
                Json.get_field "resume_pending" g |> Option.and_then ~fn:Json.get_bool
                |> Option.unwrap_or ~default:false;
            });
        queue =
          Json.get_field "queue" j |> Option.and_then ~fn:Json.get_array |> Option.unwrap_or ~default:[]
          |> List.filter_map ~fn:(fun q ->
            let body = s q "body" in
            let queue_id = s q "id" in
            if String.is_empty queue_id || String.is_empty body then None
            else
              Some
                {
                  queue_id;
                  prompt = s q "prompt";
                  body;
                  headers =
                    Json.get_field "headers" q |> Option.and_then ~fn:Json.get_object
                    |> Option.unwrap_or ~default:[]
                    |> List.filter_map ~fn:(fun (k, v) ->
                      Json.get_string v |> Option.map ~fn:(fun x -> (k, x)));
                  created_ms = i q "created_ms";
                });
        races =
          Json.get_field "races" j |> Option.and_then ~fn:Json.get_array |> Option.unwrap_or ~default:[]
          |> List.filter_map ~fn:(fun r ->
            let race_id = s r "id" in
            if String.is_empty race_id then None
            else
              Some
                {
                  race_id;
                  request_id = s r "request_id";
                  prompt = s r "prompt";
                  source_repo = s r "source_repo";
                  base_ref = s r "base_ref";
                  summary = s r "summary";
                  created_ms = i r "created_ms";
                  seats =
                    Json.get_field "seats" r |> Option.and_then ~fn:Json.get_array
                    |> Option.unwrap_or ~default:[]
                    |> List.map ~fn:(fun x ->
                      {
                        seat_name = s x "seat";
                        worktree_path = s x "worktree";
                        branch = s x "branch";
                        base_ref = s x "base_ref";
                        answer = s x "answer";
                        status = (let v = s x "status" in if String.is_empty v then "error" else v);
                        error = s x "error";
                        latency_ms = i x "latency_ms";
                      });
                });
      }

let save = fun (t : t) ~path ->
  let threads = recent t ~limit:keep in
  if ConcurrentHashMap.length t > keep + 20 then
    List.enumerate (ConcurrentHashMap.values t |> List.sort ~compare:(fun a b -> Int.compare b.updated_ms a.updated_ms))
    |> List.for_each ~fn:(fun (n, th) -> if n >= keep then ignore (ConcurrentHashMap.remove t ~key:th.id));
  match Path.from_string path with
  | Error _ -> ()
  | Ok p ->
      let _ =
        Fs.write
          (Json.to_string (Json.array (List.map threads ~fn:to_storage_json)))
          p
      in
      ()

let load = fun (t : t) ~path ->
  match Path.from_string path with
  | Error _ -> ()
  | Ok p -> (
      match Fs.read_to_string p with
      | Error _ -> ()
      | Ok content -> (
          match Json.from_string content |> Result.to_option |> Option.and_then ~fn:Json.get_array with
          | None -> ()
          | Some items ->
              List.for_each items ~fn:(fun j ->
                match of_json j with
                | Some th -> ignore (ConcurrentHashMap.insert t ~key:th.id ~value:th)
                | None -> ())
        )
    )
