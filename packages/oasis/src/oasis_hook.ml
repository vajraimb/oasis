open Std
open Std.Collections

(** Runs the repository's [setup] / [archive] commands. The commands come from
    [oasis.yaml] at the base commit and are only run when the user opted in
    ([workspace.run_repo_hooks]) or explicitly asked from the dashboard. The
    child gets a clean environment: only the usual system variables, the
    repository's literal [env] entries, and the names it listed in
    [env_passthrough]. Provider API keys are not inherited. *)

type result = {
  hr_ok: bool;
  hr_output: string;
  hr_truncated: bool;
  hr_timed_out: bool;
  hr_exit_code: int;
  hr_failed_command: string;
}

let max_output = 32 * 1024

let base_env_keys = [
  "PATH";
  "LANG";
  "LC_ALL";
  "TERM";
  "USER";
  "LOGNAME";
  "SHELL";
  "TMPDIR";
]

let now_ms = fun () -> Oasis_signals.now_ms ()

let args_array = fun items ->
  Array.init ~count:(List.length items) ~fn:(fun i ->
      List.get_unchecked items ~at:i)

let read_pipe = fun file chunks total max_bytes ->
  let raw = IO.Bytes.create ~size:8192 in
  match Fs.File.read file raw ~offset:0 ~len:8192 with
  | Ok n when n > 0 ->
      let chunk = IO.Bytes.to_string raw in
      let len = String.length chunk in
      let piece =
        if n < len then String.sub chunk ~offset:0 ~len:n else chunk
      in
      chunks := piece :: !chunks;
      total := !total + n;
      !total <= max_bytes
  | _ -> false

let child_env = fun ~env ~passthrough ->
  let inherited =
    base_env_keys
    |> List.filter_map ~fn:(fun k ->
           match Env.var Env.String ~name:k with
           | Some v -> Some (k, v)
           | None -> None)
  in
  let home =
    match Env.var Env.String ~name:"HOME" with
    | Some h -> [ ("HOME", h) ]
    | None -> []
  in
  let passed =
    passthrough
    |> List.filter_map ~fn:(fun k ->
           match Env.var Env.String ~name:k with
           | Some v -> Some (k, v)
           | None -> None)
  in
  (* later entries win in [env -i]; the repository's literal values are last *)
  home @ inherited @ passed @ env

let run_one = fun ~cwd ~command ~env ~deadline ->
  let stdio =
    {
      Process.stdin = Process.Stdin.Null;
      stdout = Process.Stdout.Pipe;
      stderr = Process.Stderr.Pipe;
    }
  in
  let argv =
    ("-i" :: List.map env ~fn:(fun (k, v) -> k ^ "=" ^ v))
    @ [ "/usr/bin/perl"; "-e"; Oasis_agent.group_leader_script; "--" ]
    @ [ "/bin/sh"; "-c"; command ]
  in
  match
    Oasis_proc.spawn ~program:"/usr/bin/env" ~args:(args_array argv)
      ~current_dir:cwd ~stdio ()
  with
  | Error e -> Error ("cannot start hook: " ^ Process.error_to_string e)
  | Ok proc -> (
      match (Process.stdout proc, Process.stderr proc) with
      | (Some out_file, Some err_file) ->
          Oasis_proc.protect
            ~finally:(fun () ->
              let _ = Oasis_proc.reap_close proc in
              ())
            (fun () ->
              let out = ref [] in
              let err = ref [] in
              let out_total = ref 0 in
              let err_total = ref 0 in
              let too_big = ref false in
              let timed_out = ref false in
              let code = ref 1 in
              let drain () =
                let rec go file chunks total =
                  if !too_big then ()
                  else
                    let more =
                      read_pipe file chunks total (max_output * 2)
                    in
                    if !total > max_output * 2 then too_big := true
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
                  timed_out := true;
                  Oasis_agent.kill_group proc;
                  ())
                else
                  let progressed =
                    read_pipe out_file out out_total (max_output * 2)
                  in
                  let progressed_err =
                    read_pipe err_file err err_total (max_output * 2)
                  in
                  if !out_total > max_output * 2 || !err_total > max_output * 2
                  then (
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
                    | Ok (Some _) ->
                        if progressed || progressed_err then loop ()
                        else (
                          Oasis_proc.pause_ms 20;
                          loop ())
                    | Error _ ->
                        code := 1;
                        drain ()
              in
              loop ();
              let stdout = String.concat "" (List.rev !out) in
              let stderr = String.concat "" (List.rev !err) in
              let output =
                if String.is_empty stderr then stdout
                else if String.is_empty stdout then stderr
                else stdout ^ "\n[stderr]\n" ^ stderr
              in
              let truncated = !too_big || String.length output > max_output in
              let output =
                if String.length output > max_output then
                  String.sub output ~offset:0 ~len:max_output
                else output
              in
              Ok
                ( {
                    hr_ok = (not !timed_out) && !code = 0;
                    hr_output = output;
                    hr_truncated = truncated;
                    hr_timed_out = !timed_out;
                    hr_exit_code = !code;
                    hr_failed_command = "";
                  },
                  !timed_out ))
      | _ ->
          let _ = Oasis_proc.reap_close proc in
          Error "hook pipes unavailable")

(** Runs [commands] in order, stopping at the first failure. [timeout_s] is
    the budget for the whole hook, not each command. *)
let run = fun ~cwd ~commands ~env ~passthrough ~timeout_s ->
  if List.is_empty commands then
    {
      hr_ok = true;
      hr_output = "";
      hr_truncated = false;
      hr_timed_out = false;
      hr_exit_code = 0;
      hr_failed_command = "";
    }
  else
    let deadline = now_ms () + (max 1 timeout_s * 1000) in
    let env = child_env ~env ~passthrough in
    let rec go acc = function
      | [] ->
          {
            hr_ok = true;
            hr_output = acc;
            hr_truncated = false;
            hr_timed_out = false;
            hr_exit_code = 0;
            hr_failed_command = "";
          }
      | command :: rest -> (
          let header = "$ " ^ command ^ "\n" in
          match run_one ~cwd ~command ~env ~deadline with
          | Error e ->
              {
                hr_ok = false;
                hr_output = acc ^ header ^ e;
                hr_truncated = false;
                hr_timed_out = false;
                hr_exit_code = 1;
                hr_failed_command = command;
              }
          | Ok (r, _) ->
              let acc = acc ^ (if String.is_empty acc then "" else "\n") ^ header ^ r.hr_output in
              if not r.hr_ok then
                {
                  r with
                  hr_output = acc;
                  hr_failed_command = command;
                }
              else go acc rest)
    in
    let r = go "" commands in
    let truncated = String.length r.hr_output > max_output in
    {
      r with
      hr_output =
        (if truncated then
           String.sub r.hr_output ~offset:0 ~len:max_output
         else r.hr_output);
      hr_truncated = r.hr_truncated || truncated;
    }
