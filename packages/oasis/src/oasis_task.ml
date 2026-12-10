open Std
open Std.Collections

(** Async task registry: long-running agent tasks get a task_id immediately
    and their result is stored here for polling via oasis_task_status.

    Results are kept for [default_ttl_ms] after they finish, then pruned by
    the queue scheduler. A finished task is idle state, not a live process;
    dropping it keeps a long-running gateway from accumulating every answer
    it ever produced. Running tasks are never pruned. *)

type status =
  | Running
  | Done of string
  | Failed of string

type entry = {
  status: status;
  touched_ms: int;
}

type t = (string, entry) ConcurrentHashMap.t

let default_ttl_ms = 60 * 60 * 1000

let init = fun () -> ConcurrentHashMap.with_capacity ~size:64

let status_of_string = fun s ->
  match s with
  | "running" -> "running"
  | "done" -> "done"
  | "failed" -> "failed"
  | _ -> "unknown"

let insert = fun (t : t) ~task_id ->
  ConcurrentHashMap.insert t ~key:task_id
    ~value:{ status = Running; touched_ms = Oasis_signals.now_ms () }

let set = fun (t : t) ~task_id ~status ->
  ConcurrentHashMap.insert t ~key:task_id
    ~value:{ status; touched_ms = Oasis_signals.now_ms () }

let get = fun (t : t) ~task_id ->
  ConcurrentHashMap.get t ~key:task_id |> Option.map ~fn:(fun e -> e.status)

(** Drops finished results older than [ttl_ms]. Returns how many were
    removed. A missing entry is already idle, so it is not counted. *)
let prune = fun (t : t) ~now_ms ~ttl_ms ->
  let stale = ref [] in
  ConcurrentHashMap.for_each t ~fn:(fun task_id (e : entry) ->
    match e.status with
    | Running -> ()
    | Done _ | Failed _ ->
        if now_ms - e.touched_ms >= ttl_ms then stale := task_id :: !stale);
  List.for_each !stale ~fn:(fun task_id ->
    ignore (ConcurrentHashMap.remove t ~key:task_id));
  List.length !stale

(** Short unique id: random hex pairs. *)
let new_id = fun () ->
  let pick bound =
    match Random.int bound with
    | Ok v -> v
    | Error _ -> 0
  in
  "task-" ^ Int.to_string (pick 1000000000) ^ "-" ^ Int.to_string (pick 1000000)
