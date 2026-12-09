open Std

(** Git worktrees for conversations that are explicitly bound to a source
    repository. Oasis keeps the ordinary per-thread workspace as the default;
    this module only runs when [workspace.mode] says so and the request names
    a repository. It shells out to the system [git]; no Git binding is used. *)

type info = {
  source_repo: string;
  worktree_path: string;
  branch: string;
  base_ref: string;
}

type diff = {
  diff: string;
  status: string;
  untracked: string list;
  truncated: bool;
}

type remove_result = {
  removed: bool;
  branch_kept: string;
}

let max_capture = 2 * 1024 * 1024

let max_diff = 512 * 1024

let max_status = 64 * 1024

let max_untracked = 200

let now_ms = fun () -> Oasis_signals.now_ms ()

let args_array = fun items ->
  Array.init ~count:(List.length items) ~fn:(fun i -> List.get_unchecked items ~at:i)

let read_pipe = fun file chunks total max_bytes ->
  let raw = IO.Bytes.create ~size:8192 in
  match Fs.File.read file raw ~offset:0 ~len:8192 with
  | Ok n when n > 0 ->
      let chunk = IO.Bytes.to_string raw in
      let len = String.length chunk in
      let piece = if n < len then String.sub chunk ~offset:0 ~len:n else chunk in
      chunks := piece :: !chunks;
      total := !total + n;
      !total <= max_bytes
  | _ -> false

(** Runs git with stdout and stderr captured. Returns the exit code even when
    it is non-zero; callers decide whether that is an error. *)
let capture = fun ~cwd args ->
  let stdio =
    {
      Process.stdin = Process.Stdin.Null;
      stdout = Process.Stdout.Pipe;
      stderr = Process.Stderr.Pipe;
    }
  in
  match
    Oasis_proc.spawn ~program:"/usr/bin/git" ~args:(args_array args)
      ~current_dir:cwd ~stdio ()
  with
  | Error e -> Error ("cannot run git: " ^ Process.error_to_string e)
  | Ok proc -> (
      match (Process.stdout proc, Process.stderr proc) with
      | (Some out_file, Some err_file) ->
          Oasis_proc.protect
            ~finally:(fun () -> let _ = Oasis_proc.reap_close proc in ())
            (fun () ->
              let deadline = now_ms () + 15000 in
              let out = ref [] in
              let err = ref [] in
              let out_total = ref 0 in
              let err_total = ref 0 in
              let code = ref 1 in
              let too_big = ref false in
              let drain () =
                let rec go file chunks total =
                  if !too_big then ()
                  else
                    let more = read_pipe file chunks total max_capture in
                    if !total > max_capture then too_big := true
                    else if more then go file chunks total
                    else ()
                in
                go out_file out out_total;
                go err_file err err_total
              in
              let rec loop () =
                if !too_big then (
                  let _ = Oasis_proc.kill proc ~signal:9 in
                  ())
                else if now_ms () > deadline then (
                  too_big := true;
                  let _ = Oasis_proc.kill proc ~signal:9 in
                  ())
                else
                  let progressed = read_pipe out_file out out_total max_capture in
                  let progressed_err = read_pipe err_file err err_total max_capture in
                  if !out_total > max_capture || !err_total > max_capture then (
                    too_big := true;
                    let _ = Oasis_proc.kill proc ~signal:9 in
                    ())
                  else
                    match Oasis_proc.try_wait proc with
                    | Ok (Some (Process.Exited c)) ->
                        code := c;
                        drain ()
                    | Ok (Some (Process.Signaled _)) ->
                        code := 137;
                        drain ()
                    | Ok None ->
                        if progressed || progressed_err then loop ()
                        else (
                          Oasis_proc.pause_ms 20;
                          loop ())
                    | Error _ ->
                        code := 1;
                        drain ()
                    | Ok _ ->
                        code := 1;
                        drain ()
              in
              loop ();
              Ok
                ( String.concat "" (List.rev !out),
                  String.concat "" (List.rev !err),
                  !code,
                  !too_big ))
      | _ ->
          let _ = Oasis_proc.reap_close proc in
          Error "git pipes unavailable")

let git_raw = fun ~cwd args -> capture ~cwd args

let git = fun ?(cwd = ".") args ->
  match git_raw ~cwd args with
  | Error e -> Error e
  | Ok (out, err, code, truncated) ->
      if truncated then Error "git output too large"
      else if not (code = 0) then
        let detail = String.trim err in
        let detail = if String.is_empty detail then String.trim out else detail in
        Error (if String.is_empty detail then "git exited with " ^ Int.to_string code else detail)
      else Ok out

let abs_path = fun path ->
  let path = Oasis_agent.expand_user (String.trim path) in
  if String.is_empty path then Error "empty path"
  else
    let path = Oasis_agent.absolute path in
    match Path.from_string path with
    | Error _ -> Error ("bad path: " ^ path)
    | Ok p -> Ok (Path.to_string p)

let abs_dir = fun path ->
  match abs_path path with
  | Error e -> Error e
  | Ok path -> (
      match Path.from_string path with
      | Error _ -> Error ("bad path: " ^ path)
      | Ok p -> (
          match Fs.canonicalize p with
          | Error _ -> Error ("path does not exist: " ^ path)
          | Ok canonical ->
              let path = Path.to_string canonical in
              match Fs.is_dir canonical with
              | Ok true -> Ok path
              | _ -> Error ("not a directory: " ^ path)))

let is_repo = fun path ->
  match git ~cwd:path [ "rev-parse"; "--git-dir" ] with
  | Ok _ -> true
  | Error _ -> false

let head_commit = fun path ->
  match git ~cwd:path [ "rev-parse"; "HEAD" ] with
  | Error e -> Error e
  | Ok out ->
      let commit = String.trim out in
      if String.is_empty commit then Error "repository has no HEAD commit"
      else Ok commit

(** Reads [path] as it exists in [rev], without touching the working tree.
    Returns [Ok None] when the path is absent from that revision. *)
let read_file_at = fun ~source_repo ~rev ~path ->
  if String.is_empty (String.trim rev) || String.is_empty (String.trim path) then
    Error "empty revision or path"
  else
    match git_raw ~cwd:source_repo [ "cat-file"; "-e"; rev ^ ":" ^ path ] with
    | Error e -> Error e
    | Ok (_, _, 0, _) -> (
        match git ~cwd:source_repo [ "show"; rev ^ ":" ^ path ] with
        | Ok out -> Ok (Some out)
        | Error e -> Error e)
    | Ok _ -> Ok None

let has_unmerged = fun path ->
  match git ~cwd:path [ "ls-files"; "-u" ] with
  | Error _ -> true
  | Ok out -> not (String.is_empty (String.trim out))

let has_submodule_conflict = fun path ->
  match git ~cwd:path [ "submodule"; "status" ] with
  | Error _ -> false
  | Ok out ->
      String.split ~by:"\n" out
      |> List.any ~fn:(fun line ->
        let line = String.trim line in
        if String.is_empty line then false else Char.equal (String.get_unchecked line ~at:0) 'U')

let branch_exists = fun path branch ->
  match git ~cwd:path [ "branch"; "--list"; branch ] with
  | Error _ -> true
  | Ok out -> not (String.is_empty (String.trim out))

(** Creates [<worktree_root>/<thread-id>[-<label>]] on branch
    [oasis/<thread-id>[-<label>]] from [base_ref] (or the repository's
    current HEAD when it is omitted). Race seats pass a label and one shared
    base commit so every seat's diff starts from the same place. The caller
    stores the returned commit as [base_ref]; a moving branch name is never
    used as the diff baseline. *)
let create_worktree = fun ~worktree_root ?(label = "") ?base_ref ~source_repo ~thread_id () ->
  let suffix = if String.is_empty label then thread_id else thread_id ^ "-" ^ label in
  if not (Oasis_workspace.valid_id suffix) then Error ("invalid worktree id: " ^ suffix)
  else
    match abs_dir source_repo with
    | Error e -> Error ("source repository: " ^ e)
    | Ok source_repo ->
        if not (is_repo source_repo) then Error ("not a git repository: " ^ source_repo)
        else if has_unmerged source_repo then Error "source repository has unmerged files"
        else if has_submodule_conflict source_repo then Error "source repository has an unresolved submodule conflict"
        else
          let base =
            match base_ref with
            | Some b when not (String.is_empty (String.trim b)) -> Ok (String.trim b)
            | _ -> head_commit source_repo
          in
          match base with
          | Error e -> Error ("cannot read HEAD: " ^ e)
          | Ok base_ref -> (
              match git ~cwd:source_repo [ "cat-file"; "-e"; base_ref ^ "^{commit}" ] with
              | Error e -> Error ("baseline commit is not available (shallow clone?): " ^ e)
              | Ok _ ->
                  let branch = "oasis/" ^ suffix in
                  if branch_exists source_repo branch then
                    Error ("branch already exists: " ^ branch)
                  else
                    match abs_path worktree_root with
                    | Error e -> Error ("worktree root: " ^ e)
                    | Ok root ->
                        let worktree_path = root ^ "/" ^ suffix in
                        (match Path.from_string root with
                         | Error _ -> Error ("bad worktree root: " ^ root)
                         | Ok root_path -> (
                             match Fs.create_dir_all root_path with
                             | Error e -> Error ("cannot create worktree root: " ^ IO.error_message e)
                             | Ok () ->
                                 if Oasis_agent.is_dir worktree_path then
                                   Error ("worktree directory already exists: " ^ worktree_path)
                                 else
                                   match
                                     git ~cwd:source_repo
                                       [ "worktree"; "add"; "-b"; branch; worktree_path; base_ref ]
                                   with
                                   | Error e -> Error ("git worktree add failed: " ^ e)
                                   | Ok _ ->
                                       Ok { source_repo; worktree_path; branch; base_ref })))

let is_ancestor = fun ~cwd ~ancestor ~descendant ->
  match git_raw ~cwd [ "merge-base"; "--is-ancestor"; ancestor; descendant ] with
  | Error _ -> false
  | Ok (_, _, 0, _) -> true
  | Ok _ -> false

(** Removes only the worktree directory. The branch is never deleted; an
    unmerged branch is reported so the caller can tell the user. *)
let remove_worktree = fun ~source_repo ~worktree_path ~branch ~base_ref ->
  if String.is_empty worktree_path then Ok { removed = false; branch_kept = "" }
  else
    match abs_dir source_repo with
    | Error e -> Error ("source repository: " ^ e)
    | Ok source_repo ->
        let merged =
          if String.is_empty branch || String.is_empty base_ref then false
          else is_ancestor ~cwd:source_repo ~ancestor:branch ~descendant:base_ref
        in
        match
          git ~cwd:source_repo
            [ "worktree"; "remove"; "--force"; worktree_path ]
        with
        | Error e -> Error ("git worktree remove failed: " ^ e)
        | Ok _ ->
            let _ = git ~cwd:source_repo [ "worktree"; "prune" ] in
            Ok
              {
                removed = true;
                branch_kept = if merged then "" else branch;
              }

let take_limited = fun text limit ->
  if String.length text <= limit then (text, false) else (String.sub text ~offset:0 ~len:limit, true)

(** The [b/...] path of a [diff --git a/... b/...] header, when it can be
    read. Git quotes unusual paths; those are left unfiltered. *)
let diff_header_path = fun line ->
  if not (String.starts_with ~prefix:"diff --git " line) then None
  else
    let rest = String.sub line ~offset:11 ~len:(String.length line - 11) in
    match String.index_of rest ~char:' ' with
    | None -> None
    | Some i ->
        let after = String.sub rest ~offset:(i + 1) ~len:(String.length rest - i - 1) in
        if String.starts_with ~prefix:"b/" after then
          Some (String.sub after ~offset:2 ~len:(String.length after - 2))
        else None

let filter_diff = fun ~ignore text ->
  if List.is_empty ignore then text
  else
    let lines = String.split ~by:"\n" text in
    let rec go keep acc = function
      | [] -> String.concat "\n" (List.rev acc)
      | line :: rest -> (
          match diff_header_path line with
          | Some path ->
              if Oasis_repo.path_ignored ignore path then go false acc rest
              else go true (line :: acc) rest
          | None -> if keep then go keep (line :: acc) rest else go keep acc rest)
    in
    go true [] lines

(** A porcelain line's path. Renames use the destination side. *)
let porcelain_path = fun line ->
  let n = String.length line in
  if n < 4 then None
  else
    let rest = String.sub line ~offset:3 ~len:(n - 3) in
    let rest =
      match String.index_of rest ~char:'>' with
      | Some i ->
          String.sub rest ~offset:(i + 1) ~len:(String.length rest - i - 1)
          |> String.trim
      | None -> String.trim rest
    in
    let rest =
      if
        String.length rest >= 2
        && Char.equal (String.get_unchecked rest ~at:0) '"'
        && Char.equal (String.get_unchecked rest ~at:(String.length rest - 1)) '"'
      then String.sub rest ~offset:1 ~len:(String.length rest - 2)
      else rest
    in
    if String.is_empty rest then None else Some rest

let filter_status = fun ~ignore text ->
  if List.is_empty ignore then text
  else
    String.split ~by:"\n" text
    |> List.filter ~fn:(fun line ->
           if String.is_empty (String.trim line) then false
           else
             match porcelain_path line with
             | Some path -> not (Oasis_repo.path_ignored ignore path)
             | None -> true)
    |> String.concat "\n"

let diff = fun ~ignore ~worktree_path ~base_ref ->
  match abs_dir worktree_path with
  | Error e -> Error ("worktree: " ^ e)
  | Ok worktree_path ->
      if String.is_empty base_ref then Error "no base commit"
      else
        match git_raw ~cwd:worktree_path [ "diff"; "--no-color"; base_ref ] with
        | Error e -> Error e
        | Ok (raw_diff, err, code, raw_truncated) ->
            if not (code = 0) then
              let detail = String.trim err in
              Error (if String.is_empty detail then "git diff failed" else detail)
            else
              let raw_diff = filter_diff ~ignore raw_diff in
              let diff_text, diff_truncated = take_limited raw_diff max_diff in
              let status_text, status_truncated =
                match git_raw ~cwd:worktree_path [ "status"; "--porcelain" ] with
                | Error _ -> ("", false)
                | Ok (raw, _, _, truncated) ->
                    let raw = filter_status ~ignore raw in
                    take_limited raw max_status
                    |> fun (s, t) -> (s, t || truncated)
              in
              let all_untracked =
                String.split ~by:"\n" status_text
                |> List.filter_map ~fn:(fun line ->
                  if String.starts_with ~prefix:"?? " line then
                    Some (String.sub line ~offset:3 ~len:(String.length line - 3))
                  else None)
              in
              let untracked = List.take all_untracked ~len:max_untracked in
              Ok
                {
                  diff = diff_text;
                  status = status_text;
                  untracked;
                  truncated =
                    raw_truncated || diff_truncated || status_truncated
                    || List.length all_untracked > max_untracked;
                }
