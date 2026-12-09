open Std
open Std.Collections

module Json = Std.Data.Json

(** Local AI-agent adapters: run headless agent CLIs (Claude Code, Gemini CLI,
    Codex) as subprocesses and expose their output as chat streams.
    Agent subprocesses live on blocking lanes. They run until they exit or
    are cancelled; a watchdog kills them only when [timeout_s] > 0 (set by
    config or by the caller). Grok's [--single] turn also stays up after it
    has finished (it keeps a login refresh running), so a finished turn or
    ten minutes without any output closes that run with the text it already
    wrote. *)

type agent = {
  name: string;
  command: string;
  args_template: string list;
  home: string;
  models: string list;
  workdir: string;
  timeout_s: int;
  capabilities: string list;
  tier: int;
  strengths: string list;
  weaknesses: string list;
  context_window: int;
  max_output: int;
  latency: string;
  enabled: bool;
  concurrency_limit: int;
  allowed_workdirs: string list;
  env_passthrough: string list;
  extra_env: (string * string) list;  (** literal variables from oasis.yaml *)
  resume_args: string list;  (** [{session}] placeholder; [] = default for the CLI *)
  adapter: string;  (** built-in adapter override; "" = infer from [command] *)
}

type Message.t +=
  | Agent_line of int * string
  | Agent_done of int * int * string
  | Agent_timeout of int
  | Agent_spawned of int * Process.t

let contains_cap = fun (a : agent) cap ->
  List.any a.capabilities ~fn:(String.equal cap)

let fit = fun (a : agent) ~category ->
  let base = 40 + (min 5 (max 1 a.tier)) * 10 in
  let with_strength =
    if List.any a.strengths ~fn:(String.equal category) then base + 10 else base
  in
  if List.any a.weaknesses ~fn:(String.equal category) then
    max 0 (with_strength - 10)
  else
    min 100 with_strength

(** Replace {prompt} / {model} placeholders in the args template. *)
let build_args = fun (a : agent) ~model ~prompt ->
  List.map
    a.args_template
    ~fn:(fun arg ->
      let arg =
        if String.equal arg "{prompt}" then prompt else arg
      in
      if String.equal arg "{model}" then model else arg)

(* ---------- sessions ---------- *)

let command_name = fun (a : agent) ->
  if not (String.is_empty (String.trim a.adapter)) then
    (Oasis_adapter.for_command ~override:a.adapter ~resume_args:[] a.command).Oasis_adapter.id
  else
    match List.rev (String.split_on_char '/' a.command) with n :: _ -> n | [] -> a.command

(** The capability/quota adapter for this agent. *)
let adapter_of = fun (a : agent) ->
  Oasis_adapter.for_command ~override:a.adapter ~resume_args:a.resume_args a.command

(** How each known CLI resumes a session by id (verified with claude 2.x,
    cursor-agent, gemini, grok; kimi per its help; pie headless `--resume`). *)
let default_resume_args = Oasis_adapter.default_resume_args

let resume_args = fun (a : agent) ->
  if List.is_empty a.resume_args then (adapter_of a).Oasis_adapter.resume_args else a.resume_args

(** The agent set up to continue [session], or None when its CLI has no
    known way to resume. The resume flags go first: some templates end in
    a flag that takes the prompt as its value ([-p {prompt}]). DeepSeek's
    headless profile is the exception: [--session-id] belongs to the profile,
    so it has to follow [--profile headless] and sit in front of the task. *)
let with_resume = fun (a : agent) ~session ->
  match command_name a with
  | "codex" ->
      (* `exec resume <id>` keeps the flags that already follow `exec`. *)
      let rest =
        match a.args_template with
        | "exec" :: tail -> tail
        | other -> other
      in
      Some { a with args_template = "exec" :: "resume" :: session :: rest }
  | "dsh" -> (
      match resume_args a with
      | [] -> None
      | ra ->
          let ra = List.map ra ~fn:(fun x -> if String.equal x "{session}" then session else x) in
          let rec before_prompt = fun acc rest ->
            match rest with
            | [] -> List.rev acc @ ra
            | "{prompt}" :: tail -> List.rev acc @ ra @ ("{prompt}" :: tail)
            | head :: tail -> before_prompt (head :: acc) tail
          in
          Some { a with args_template = before_prompt [] a.args_template }
    )
  | _ -> (
      match resume_args a with
      | [] -> None
      | ra ->
          let ra = List.map ra ~fn:(fun x -> if String.equal x "{session}" then session else x) in
          Some { a with args_template = ra @ a.args_template }
    )

(** Removes a flag and its following value. Used before adding the approval
    flags so a user template cannot keep [--dangerously-skip-permissions] or
    a bypass permission mode. *)
let strip_flag_with_value = fun args flags ->
  let rec loop acc = function
    | [] -> List.rev acc
    | x :: rest when List.any flags ~fn:(String.equal x) -> (
        match rest with
        | [] -> List.rev acc
        | _ :: tail -> loop acc tail)
    | x :: rest -> loop (x :: acc) rest
  in
  loop [] args

(** Starts a Claude Code turn with the MCP approval tool instead of bypassing
    permissions. The MCP config file registers Oasis and carries the thread
    id, so [oasis_approve] knows which thread is blocked even when the same
    agent is running in more than one conversation. *)
let with_permission_tool = fun (a : agent) ~tool ~mcp_config ->
  let args =
    List.filter a.args_template ~fn:(fun x ->
      not (String.equal x "--dangerously-skip-permissions"))
  in
  let args =
    strip_flag_with_value args
      [ "--permission-mode"; "--permission-prompt-tool"; "--mcp-config" ]
  in
  let extra =
    [
      "--permission-mode";
      "default";
      "--permission-prompt-tool";
      tool;
      "--mcp-config";
      mcp_config;
    ]
  in
  let rec before_prompt acc = function
    | [] -> List.rev acc @ extra
    | "{prompt}" :: tail -> List.rev acc @ extra @ ("{prompt}" :: tail)
    | x :: tail -> before_prompt (x :: acc) tail
  in
  { a with args_template = before_prompt [] args }

(** The CLI session id a stdout line announces ([session_id] for claude,
    cursor-agent, gemini, pie; [sessionId] for grok). *)
let session_id_of_line = Oasis_adapter.session_id_of_line

(* ---------- output parsing ---------- *)

(** Text blocks of a stream-json [assistant] line. *)
let assistant_text = fun j ->
  match Json.get_field "message" j with
  | None -> None
  | Some message -> (
      match Json.get_field "content" message |> Option.and_then ~fn:Json.get_array with
      | None -> None
      | Some blocks ->
          let texts =
            List.filter_map blocks ~fn:(fun block ->
              match Json.get_field "type" block |> Option.and_then ~fn:Json.get_string with
              | Some "text" -> Json.get_field "text" block |> Option.and_then ~fn:Json.get_string
              | _ -> None)
          in
          if List.is_empty texts then None else Some (String.concat "" texts)
    )

(** [extract_text ~command line] pulls the visible assistant text from one
    line of agent stdout. Json event lines of known agent CLIs are parsed
    (Oasis_steps); other output is plain text. Returns None for lines that
    carry no user-visible text (tool events, json bookkeeping, the final
    [result] line that repeats every assistant segment). *)
let extract_text = fun ~command (line : string) ->
  match Oasis_steps.parse ~command line with
  | Some steps -> (
      match Oasis_steps.answer_piece (Oasis_steps.joiner ()) steps with
      | "" -> None
      | t -> Some t
    )
  | None ->
      if String.is_empty (String.trim line) then None
      else Some (line ^ "\n")

(** Stateful variant for whole runs: returns the answer text one line adds
    (separators included) and the work steps it carries. *)
let consume_line = fun (jn : Oasis_steps.joiner) ~command (line : string) ->
  match Oasis_steps.parse ~command line with
  | Some steps -> (Oasis_steps.answer_piece jn steps, steps)
  | None ->
      if String.is_empty (String.trim line) then ("", [])
      else (line ^ "\n", [])

(* ---------- workdir / env sandboxing (spec §5.2) ---------- *)

(** Absolute, [..]-free path with empty and [.] segments removed and no
    trailing slash ("/" stays "/"). *)
let normalize_abs_path = fun path ->
  if not (String.starts_with ~prefix:"/" path) then Error ("workdir must be absolute: " ^ path)
  else
    let segments =
      String.split ~by:"/" path
      |> List.filter ~fn:(fun s -> not (String.is_empty s || String.equal s "."))
    in
    if List.any segments ~fn:(String.equal "..") then Error ("workdir must not contain '..': " ^ path)
    else Ok ("/" ^ String.concat "/" segments)

let path_within = fun ~root path ->
  if String.equal root "/" then true
  else if String.equal path root then true
  else String.starts_with ~prefix:(root ^ "/") path

(** [resolve_workdir agent requested] is the directory the agent runs in.
    A requested workdir must sit inside [allowed_workdirs] (or the agent's own
    [workdir] when that list is empty); without a request the configured
    [workdir] is used. *)
let resolve_workdir = fun (a : agent) (requested : string option) ->
  match requested with
  | None -> Ok a.workdir
  | Some req -> (
      match normalize_abs_path req with
      | Error e -> Error e
      | Ok path ->
          let roots =
            (if List.is_empty a.allowed_workdirs then [ a.workdir ] else a.allowed_workdirs)
            |> List.filter ~fn:(fun r -> not (String.is_empty r))
            |> List.filter_map ~fn:(fun r -> normalize_abs_path r |> Result.to_option)
          in
          (* No directory of its own and no allow-list: the caller may point
             this agent at any absolute path. An allow-list, or a configured
             workdir, still confines the request. *)
          if List.is_empty roots && String.is_empty a.workdir then Ok path
          else if List.any roots ~fn:(fun root -> path_within ~root path) then Ok path
          else Error ("workdir not allowed for agent " ^ a.name ^ ": " ^ path)
    )

let expand_user = fun path ->
  let home = Env.var Env.String ~name:"HOME" in
  if String.equal path "~" then Option.unwrap_or home ~default:path
  else if String.starts_with ~prefix:"~/" path then
    match home with
    | Some h ->
        let rest = String.sub path ~offset:1 ~len:(String.length path - 1) in
        (* [&&] does not short-circuit: prove the length before the unchecked read. *)
        let h =
          if String.length h > 0 then
            let last = String.get_unchecked h ~at:(String.length h - 1) in
            if Char.equal last '/' then String.sub h ~offset:0 ~len:(String.length h - 1) else h
          else h
        in
        h ^ rest
    | None -> path
  else path

let is_dir = fun path ->
  match Path.from_string path with
  | Error _ -> false
  | Ok p -> Path.is_directory p

(** Resolves [raw] for [a] and keeps it only when that directory exists.
    An empty [raw] leaves the agent unchanged. *)
let use_workdir = fun (a : agent) raw ->
  let raw = String.trim raw in
  if String.is_empty raw then Ok a
  else
    match resolve_workdir a (Some (expand_user raw)) with
    | Error e -> Error e
    | Ok path when String.is_empty path -> Ok a
    | Ok path ->
        if is_dir path then Ok { a with workdir = path } else Error ("工作目录不存在：" ^ path)

(** Variables a child agent inherits; everything else (API keys in
    particular) is dropped. *)
let base_env_keys = [ "PATH"; "LANG"; "LC_ALL"; "TERM"; "USER"; "LOGNAME"; "SHELL"; "TMPDIR" ]

let file_exists = fun path ->
  match Path.from_string path with
  | Error _ -> false
  | Ok p -> (match Fs.exists p with Ok true -> true | _ -> false)

(** The desktop app is logged in, but a standalone [codebuddy] cannot decrypt
    that session. When the app is running it publishes a local broker, and
    [workbuddy-desktop] sends the prompt through it. *)
let prefer_desktop_bridge = fun ~command ~script_exists ~endpoint_exists ->
  String.equal command "codebuddy" && script_exists && endpoint_exists

let desktop_script = fun () ->
  match Env.var Env.String ~name:"HOME" with
  | None -> None
  | Some home ->
      let installed = home ^ "/.oasis/bin/workbuddy-desktop" in
      if file_exists installed then Some installed
      else
        match Env.current_dir () with
        | Ok cwd ->
            let dev = Path.to_string cwd ^ "/scripts/workbuddy-desktop" in
            if file_exists dev then Some dev else None
        | Error _ -> None

let via_desktop = fun (a : agent) ->
  if not (String.equal (command_name a) "codebuddy") then a
  else
    match Env.var Env.String ~name:"HOME" with
    | None -> a
    | Some home ->
        let endpoint = home ^ "/.workbuddy/wbipc/endpoint.json" in
        match desktop_script () with
        | Some script when prefer_desktop_bridge ~command:"codebuddy" ~script_exists:true ~endpoint_exists:(file_exists endpoint) ->
            { a with command = script; args_template = [ "{prompt}" ]; resume_args = [] }
        | _ -> a

(** [cli/bin/codebuddy] -> [cli/dist]. A bare command uses the app bundle. *)
let codebuddy_dist = fun command ->
  let script =
    if String.contains command "/" then command
    else "/Applications/WorkBuddy.app/Contents/Resources/app.asar.unpacked/cli/bin/codebuddy"
  in
  match List.rev (String.split ~by:"/" script) with
  | _file :: "bin" :: rest -> String.concat "/" (List.rev ("dist" :: rest))
  | _ -> ""

(** WorkBuddy 5.9 ships only [codebuddy-lite-wb.mjs]. [codebuddy -p] otherwise
    loads [dist/codebuddy-headless], and when that file is gone the script
    falls through to [dist/codebuddy] and exits 1. The lite bundle is the one
    that exists, and later releases still fall back from it. *)
let codebuddy_bundle_vars = fun ~lite ~headless ->
  if lite && not headless then [ ("CODEBUDDY_FORCE_LITE_WB_BUNDLE", "1") ] else []

let codebuddy_bundle_env = fun command ->
  let dist = codebuddy_dist command in
  if String.is_empty dist then []
  else
    let lite =
      file_exists (dist ^ "/codebuddy-lite-wb.mjs") || file_exists (dist ^ "/codebuddy-lite-wb.js")
    in
    let headless =
      file_exists (dist ^ "/codebuddy-headless.js") || file_exists (dist ^ "/codebuddy-headless.cjs")
    in
    codebuddy_bundle_vars ~lite ~headless

let env_forces_lite = fun pairs ->
  List.any pairs ~fn:(fun (k, v) ->
    String.equal k "CODEBUDDY_FORCE_LITE_WB_BUNDLE" && (String.equal v "1" || String.equal v "true"))

let missing_codebuddy_bundle = fun note ->
  let e = String.lowercase_ascii note in
  String.contains e "cannot find module '../dist/codebuddy"
  || String.contains e "cannot find module \"../dist/codebuddy"

(** Variables a known CLI needs on top of [child_env]. WorkBuddy otherwise
    downloads its built-in plugin marketplaces before answering. That
    download writes nothing to stdout, so the run looks empty until it is
    cancelled. *)
let cli_env = fun (a : agent) ->
  match command_name a with
  | "codebuddy" -> ("CODEBUDDY_SKIP_BUILTIN_MARKETPLACE", "1") :: codebuddy_bundle_env a.command
  | "claude" ->
      (* The permission prompt tool blocks until a human decides; give the
         MCP call enough time to cover approval.timeout_s. *)
      [ ("MCP_TIMEOUT", "60000"); ("MCP_TOOL_TIMEOUT", "600000") ]
  | _ -> []

let child_env = fun ?(extra = []) (a : agent) ->
  let inherited =
    base_env_keys @ a.env_passthrough
    |> List.filter ~fn:(fun k -> not (String.equal k "HOME"))
    |> List.filter_map ~fn:(fun k ->
      match Env.var Env.String ~name:k with
      | Some v -> Some (k, v)
      | None -> None)
  in
  let home =
    if not (String.is_empty a.home) then Some a.home else Env.var Env.String ~name:"HOME"
  in
  let base =
    match home with
    | Some h -> ("HOME", h) :: inherited
    | None -> inherited
  in
  let from_cli =
    List.filter (cli_env a) ~fn:(fun (k, _) ->
      not (List.any extra ~fn:(fun (ek, _) -> String.equal ek k)))
  in
  (* repository variables first; CLI-specific values such as MCP timeouts
     must still win over a repository that names the same key *)
  let launch = a.extra_env @ from_cli @ extra in
  let base =
    List.filter base ~fn:(fun (k, _) ->
      not (List.any launch ~fn:(fun (ek, _) -> String.equal ek k)))
  in
  launch @ base

(* ---------- execution ---------- *)

(** Runs [agent.command] under [env -i] so the child sees only
    [child_env]: [Process.spawn ~env] would merge into the gateway's own
    environment, which holds every upstream API key. *)
let group_leader_script =
  {|use POSIX ':sys_wait_h';
setpgrp(0, 0);
my $gateway = getppid();
my $pid = fork();
exit 127 unless defined $pid;
if ($pid == 0) { exec { $ARGV[0] } @ARGV or exit 127 }
my $st = 0;
while (1) {
  my $r = waitpid($pid, WNOHANG);
  if ($r == $pid) { $st = $?; last }
  last if $r < 0;
  if (getppid() != $gateway) {
    my (%kids, @group);
    if (open(my $ps, '-|', '/bin/ps', '-A', '-o', 'pid=,ppid=,pgid=')) {
      for (<$ps>) { my ($p, $pp, $pg) = split ' '; push @{$kids{$pp}}, $p; push @group, $p if $pg == $$ && $p != $$ }
      close($ps);
    }
    my @q = ($pid); my @tree;
    while (@q) { my $p = shift @q; push @tree, $p; push @q, @{$kids{$p} || []} }
    kill 'KILL', @tree, @group;
    exit 137;
  }
  select(undef, undef, undef, 0.2);
}
if (open(my $ps, '-|', '/bin/ps', '-A', '-o', 'pid=,pgid=')) {
  my @rest = map { $_->[0] } grep { $_->[1] == $$ && $_->[0] != $$ } map { [split ' '] } <$ps>;
  close($ps);
  kill 'KILL', @rest if @rest;
}
exit($st & 127 ? 128 + ($st & 127) : $st >> 8);|}

(** [dir] against the gateway's own working directory. *)
let absolute = fun dir ->
  if String.starts_with ~prefix:"/" dir then dir
  else
    match Env.current_dir () with
    | Ok cwd ->
        let rel = if String.starts_with ~prefix:"./" dir then String.sub dir ~offset:2 ~len:(String.length dir - 2) else dir in
        Path.to_string cwd ^ "/" ^ rel
    | Error _ -> dir

let spawn_proc = fun ?(extra = []) ~(agent : agent) ~args () ->
  let stdio =
    {
      Process.stdin = Process.Stdin.Null;
      stdout = Process.Stdout.Pipe;
      stderr = Process.Stderr.Pipe;
    }
  in
  let workdir =
    if String.is_empty agent.workdir then None
    else
      (* A malformed configured workdir must not kill the request lane. *)
      match Path.from_string agent.workdir with
      | Ok p -> Some p
      | Error _ -> None
  in
  let env_args = List.map (child_env ~extra agent) ~fn:(fun (k, v) -> k ^ "=" ^ v) in
  (* perl leads a fresh process group so the watchdog can kill the whole
     tree (gemini re-execs into a node child that outlives a SIGKILL of the
     parent). It also reaps the group once the agent exits: helpers such as
     cursor-agent's daemonized worker-server inherit stdout, and a pipe
     held open by them would block the reader forever. And it watches the
     gateway: once its parent is gone (restart, crash, kill -9) it kills the
     agent's whole tree instead of leaving it running unobserved. *)
  let group_leader = [ "/usr/bin/perl"; "-e"; group_leader_script; "--" ] in
  (* the agent runs in its own workdir, so a relative command path is
     pinned to the gateway's directory first; bare names still go via PATH *)
  let command = if String.contains agent.command "/" then absolute agent.command else agent.command in
  let argv = ("-i" :: env_args) @ group_leader @ (command :: Array.to_list args) in
  let args = Array.init ~count:(List.length argv) ~fn:(fun i -> List.get_unchecked argv ~at:i) in
  Oasis_proc.spawn ~program:"env" ~args ?current_dir:workdir ~stdio ()

(* The tree is collected before anything is killed: agent CLIs (grok) run
   tool commands in their own process groups, and once their parent dies
   they are reparented to launchd and can no longer be found. *)
let kill_tree_script =
  {|my $root = shift;
my %kids;
if (open(my $ps, '-|', '/bin/ps', '-A', '-o', 'pid=,ppid=')) {
  for (<$ps>) { my ($p, $pp) = split ' '; push @{$kids{$pp}}, $p }
  close($ps);
}
my @todo = ($root);
my @all;
while (@todo) { my $p = shift @todo; push @all, $p; push @todo, @{$kids{$p} || []} }
kill 'KILL', -$root;
kill 'KILL', @all;|}

(** SIGKILL the process group led by [proc] (see [spawn_proc]) and every
    descendant, wherever its process group. *)
let reap_close = Oasis_proc.reap_close

let kill_group = fun (proc : Process.t) ->
  (* Once the leader is collected its pid may belong to someone else, so
     neither the tree walk nor the direct kill may run. [Oasis_proc.kill_tree]
     holds the shared lock across check, tree kill and collection, closing
     the window where a reaped pid could be reused mid-kill; that is also
     why the perl helper is spawned raw and waited for inline instead of
     going through [Oasis_proc] (the mutex is not recursive). [reap] is
     skipped here on purpose: it never closes the pipes, and the owning
     lane may still be reading them. *)
  let stdio = { Process.stdin = Process.Stdin.Null; stdout = Process.Stdout.Null; stderr = Process.Stderr.Null } in
  Oasis_proc.kill_tree proc ~tree_kill:(fun pid ->
    (match
       Process.spawn ~program:"/usr/bin/perl" ~args:[| "-e"; kill_tree_script; Int.to_string pid |] ~stdio ()
     with
     | Error _ -> ()
     | Ok k ->
         let rec wait_killer n =
           match Process.try_wait k with
           | Ok (Some (Process.Exited _ | Process.Signaled _)) | Error _ -> ()
           | Ok _ -> if n > 0 then (Oasis_proc.pause_ms 10; wait_killer (n - 1))
         in
         wait_killer 300;
         let _ = Process.close k in
         ()))

let watchdog = fun ~(proc : Process.t) ~timeout_s ~to_pid ~leg ->
  (* SIGKILL the subprocess tree after [timeout_s]; runs on its own blocking lane *)
  if timeout_s <= 0 then () else
  ignore @@ Runtime.spawn_blocked (fun () ->
    sleep (Time.Duration.from_secs (max 1 timeout_s));
    (if Oasis_proc.exited proc then ()
     else (
         kill_group proc;
         send to_pid (Agent_timeout leg)));
    Ok ())

(** Split [pending] into complete lines, feeding each to [on_line]; returns
    the leftover partial line. *)
let feed_lines = fun ~pending ~text ~on_line ->
  let buf = ref (pending ^ text) in
  let rec loop () =
    match String.index_of !buf ~char:'\n' with
    | None -> !buf
    | Some i ->
        let line = String.sub !buf ~offset:0 ~len:i in
        let rest = String.sub !buf ~offset:(i + 1) ~len:(String.length !buf - i - 1) in
        on_line (String.trim line);
        buf := rest;
        loop ()
  in
  loop ()

(** Keep the tail of [s], capped at [n] bytes. Agent stderr is only used
    when the process fails, and the useful line is usually the last one. *)
let clip_tail = fun s n ->
  let len = String.length s in
  if len <= n then s else String.sub s ~offset:(len - n) ~len:n

(** The CLI's own "please log in" line, with a short lead so the dashboard
    (Chinese) says what to do. *)
let explain_note = fun note ->
  let note =
    String.split ~by:"\n" note
    |> List.filter ~fn:(fun line -> not (String.contains line "ioreg:"))
    |> String.concat "\n"
    |> String.trim
  in
  if String.is_empty note then ""
  else if String.contains note "use /login" || String.contains (String.lowercase_ascii note) "authentication required" then
    "WorkBuddy 桌面版的登录是加密的，单独拉起的命令行解不开。先打开 WorkBuddy 桌面应用，Oasis 会走它已经登好的账号。\n" ^ note
  else
    note

(** How [drain_proc] stopped. [Turn_finished] and [Idle] mean we killed a
    process that had already stopped producing output. *)
type drain_stop =
  | Process_exit
  | Turn_finished
  | Idle

(** Ten minutes. Grok thinks and runs tools in shorter gaps; past this with
    no stdout or stderr, the process is the leftover login refresh. *)
let grok_idle_s = 600

(** Two minutes. Any stdout or stderr byte resets the clock, so a long tool
    run that keeps printing is left alone. A process that stays completely
    quiet is not working. *)
let silence_s = 600

let idle_s_of = fun (a : agent) ->
  match command_name a with
  | "grok" -> grok_idle_s
  | _ -> silence_s

(** Poll both pipes without [Fs.File.read]. That helper waits until one fd
    is readable, so a quiet stderr stalls the loop while stdout fills and
    the CLI blocks on its own write. Returns the stderr tail and why the
    wait ended. [turn_done] is set by the caller when a line says the turn
    is finished; the process then gets two seconds to exit on its own. *)
let drain_proc = fun ~proc ~on_line ?(idle_s = 0) ?(turn_done = ref false) () ->
  let pending = ref "" in
  let err = ref "" in
  let raw = IO.Bytes.create ~size:4096 in
  let last_io = ref (Time.Instant.now ()) in
  let armed = ref None in
  let why = ref Process_exit in
  let reaped = ref false in
  let read_file = fun file ~on_chunk ->
    match file with
    | None -> false
    | Some file -> (
        match Kernel.Fs.File.read file raw ~pos:0 ~len:4096 with
        | Ok n when n > 0 ->
            let chunk = IO.Bytes.to_string raw |> fun s -> String.sub s ~offset:0 ~len:n in
            on_chunk chunk;
            last_io := Time.Instant.now ();
            true
        | _ -> false
      )
  in
  let read_once () =
    let out =
      read_file (Process.stdout proc) ~on_chunk:(fun chunk ->
        pending := feed_lines ~pending:!pending ~text:chunk ~on_line)
    in
    let err_got =
      read_file (Process.stderr proc) ~on_chunk:(fun chunk -> err := clip_tail (!err ^ chunk) 2000)
    in
    out || err_got
  in
  let exited () = Oasis_proc.exited proc in
  let flush_pending () =
    let _ = read_once () in
    if not (String.is_empty !pending) then (
      on_line !pending;
      pending := ""
    )
  in
  let killed_at = ref None in
  let reap reason =
    if not !reaped then (
      reaped := true;
      why := reason;
      killed_at := Some (Time.Instant.now ());
      kill_group proc
    )
  in
  let rec loop () =
    let got = read_once () in
    if !turn_done && Option.is_none !armed then armed := Some (Time.Instant.now ());
    if exited () then flush_pending ()
    else (
      let idle =
        idle_s > 0 && Time.Duration.to_millis (Time.Instant.elapsed !last_io) >= idle_s * 1000
      in
      let grace_over =
        match !armed with
        | Some t -> Time.Duration.to_millis (Time.Instant.elapsed t) >= 2000
        | None -> false
      in
      if grace_over then reap Turn_finished else if idle then reap Idle;
      if exited () then flush_pending ()
      else
        match !killed_at with
        | Some t when Time.Duration.to_millis (Time.Instant.elapsed t) >= 3000 -> flush_pending ()
        | _ ->
            if not got then Kernel.Thread.sleep_ns (Time.Duration.to_nanos (Time.Duration.from_millis 20));
            loop ()
    )
  in
  loop ();
  (explain_note !err, !why)

let exit_code = fun ~proc ->
  match Oasis_proc.try_wait proc with
  | Ok (Some (Process.Exited c)) -> c
  | Ok (Some (Process.Signaled s)) -> 128 + s
  | _ -> -1

(** How a finished process is reported. Pie headless: 0 finished, 1 usage or
    startup, 2 provider failed, 130 SIGINT or an aborted turn, 143 SIGTERM.
    Exit 130 and 143 are cancellations for every local agent (a signal death
    is not the agent's fault). A result event with [stop] [aborted] or
    [subtype] [interrupted] / [sigterm] is the same cancellation, even when
    the process status is 0. Cancellations use [Oasis_state.cancel_error] of
    the reason and must not trip the breaker or fall through. [detail] is a
    result event's error text, when the CLI printed one. *)
type exit_class =
  | Exit_ok
  | Exit_cancelled of string
  | Exit_failed of string

let note_tail = fun s ->
  let s = String.trim s in
  let n = String.length s in
  if n <= 400 then s else String.sub s ~offset:(n - 400) ~len:400

let classify_exit = fun ~command ~code ~note ?(stop = "") ?(subtype = "") ~detail () ->
  let attach base =
    let note = note_tail note in
    let detail = String.trim detail in
    let base = if String.is_empty note then base else base ^ ": " ^ note in
    if String.is_empty detail then base else base ^ ": " ^ detail
  in
  (* Signal exits and pie's aborted result are cancellations. The reason
     stays a bare token so [cancel_text] can name it. *)
  if code = 143 || String.equal subtype "sigterm" then Exit_cancelled "sigterm"
  else if code = 130 || String.equal subtype "interrupted" || String.equal stop "aborted" then Exit_cancelled "aborted"
  else if code = 0 then Exit_ok
  else if code = 137 then Exit_failed (attach "agent killed (SIGKILL)")
  else
    match Oasis_steps.basename command with
    | "pie" -> (
        match code with
        | 1 -> Exit_failed (attach "pie usage or startup failed")
        | 2 -> Exit_failed (attach "pie provider failed")
        | n when n < 0 -> Exit_failed (attach ("agent exited with code " ^ Int.to_string n))
        | n -> Exit_failed (attach ("pie exited with code " ^ Int.to_string n))
      )
    | _ -> Exit_failed (attach ("agent exited with code " ^ Int.to_string code))

(** Synchronous collection; call ONLY from a blocking lane. [on_line] sees
    every raw stdout line (for step extraction by the caller). *)
let collect = fun ?(idle_s = -1) ?(on_line = fun (_ : string) -> ()) ?(on_spawn = fun (_ : Process.t) -> ()) ~(agent : agent) ~model ~prompt () ->
  let agent = via_desktop agent in
  let args =
    let arg_list = build_args agent ~model ~prompt in
    Array.init ~count:(List.length arg_list) ~fn:(fun i -> List.get_unchecked arg_list ~at:i)
  in
  let idle_s = if idle_s < 0 then idle_s_of agent else idle_s in
  let lite_retry = [ ("CODEBUDDY_FORCE_LITE_WB_BUNDLE", "1") ] in
  let retry_bundle = fun ~extra ~code ~note ->
    not (code = 0)
    && String.equal (command_name agent) "codebuddy"
    && missing_codebuddy_bundle note
    && not (env_forces_lite extra)
    && not (env_forces_lite (cli_env agent))
  in
  let rec launch extra =
    match spawn_proc ~extra ~agent ~args () with
    | Error e -> Error ("agent spawn failed: " ^ Process.error_to_string e)
    | Ok proc ->
        Oasis_proc.protect ~finally:(fun () -> let _ = Oasis_proc.reap_close proc in ()) (fun () ->
        on_spawn proc;
        watchdog ~proc ~timeout_s:agent.timeout_s ~to_pid:(self ()) ~leg:0;
        let buf = ref "" in
        let jn = Oasis_steps.joiner () in
        let turn_done = ref false in
        let observe = on_line in
        let on_line line =
          if Oasis_steps.turn_finished ~command:agent.command line then turn_done := true;
          observe line;
          let text, _ = consume_line jn ~command:agent.command line in
          buf := !buf ^ text
        in
        let note, why = drain_proc ~proc ~on_line ~idle_s ~turn_done () in
        let code = exit_code ~proc in
        let detail = jn.Oasis_steps.detail in
        if retry_bundle ~extra ~code ~note then launch lite_retry
        else
          let with_note = fun msg -> if String.is_empty note then msg else msg ^ ": " ^ note in
          let closed_with_answer =
            match why with
            | Turn_finished -> true
            | Idle -> not (String.is_empty (String.trim !buf))
            | Process_exit -> false
          in
          (* A finished grok turn often leaves the process up. The text it
             already wrote is the answer, not a failure. *)
          if closed_with_answer then Ok !buf
          else
            match why with
            | Idle -> Error (with_note ("agent idle (" ^ Int.to_string idle_s ^ "s) with no answer"))
            | Turn_finished | Process_exit ->
                if code = 137 && agent.timeout_s > 0 then
                  Error (with_note ("agent timeout (" ^ Int.to_string agent.timeout_s ^ "s)"))
                else
                  match
                    classify_exit ~command:agent.command ~code ~note ~detail
                      ~stop:jn.Oasis_steps.stop ~subtype:jn.Oasis_steps.subtype ()
                  with
                  | Exit_cancelled reason -> Error ("cancelled:" ^ reason)
                  | Exit_failed msg -> Error msg
                  | Exit_ok ->
                      (* WorkBuddy reports "not logged in" on stderr and still exits 0. *)
                      if not (String.is_empty (String.trim !buf)) then Ok !buf
                      else if not (String.is_empty note) then Error note
                      else Ok !buf
        )
  in
  launch []

(** Streaming run; call ONLY from a blocking lane. Lines go to [to_pid] as
    [Agent_line], the exit code as [Agent_done]. *)
let stream = fun ~(agent : agent) ~model ~prompt ~to_pid ~leg () ->
  let agent = via_desktop agent in
  let args =
    let arg_list = build_args agent ~model ~prompt in
    Array.init ~count:(List.length arg_list) ~fn:(fun i -> List.get_unchecked arg_list ~at:i)
  in
  let idle_s = idle_s_of agent in
  let lite_retry = [ ("CODEBUDDY_FORCE_LITE_WB_BUNDLE", "1") ] in
  let retry_bundle = fun ~extra ~code ~note ->
    not (code = 0)
    && String.equal (command_name agent) "codebuddy"
    && missing_codebuddy_bundle note
    && not (env_forces_lite extra)
    && not (env_forces_lite (cli_env agent))
  in
  let rec launch extra =
    match spawn_proc ~extra ~agent ~args () with
    | Error _ ->
        send to_pid (Agent_done (leg, -1, ""));
        Ok ()
    | Ok proc ->
        Oasis_proc.protect ~finally:(fun () -> let _ = Oasis_proc.reap_close proc in ()) (fun () ->
        send to_pid (Agent_spawned (leg, proc));
        watchdog ~proc ~timeout_s:agent.timeout_s ~to_pid ~leg;
        let turn_done = ref false in
        let saw_text = ref false in
        let on_line line =
          if Oasis_steps.turn_finished ~command:agent.command line then turn_done := true;
          (match extract_text ~command:agent.command line with Some _ -> saw_text := true | None -> ());
          send to_pid (Agent_line (leg, line))
        in
        let note, why = drain_proc ~proc ~on_line ~idle_s ~turn_done () in
        let code =
          match why with
          | Turn_finished -> 0
          | Idle when !saw_text -> 0
          | Idle | Process_exit -> exit_code ~proc
        in
        let note =
          match why with
          | Idle when not !saw_text -> "agent idle (" ^ Int.to_string idle_s ^ "s) with no answer"
          | _ -> note
        in
        if retry_bundle ~extra ~code ~note then launch lite_retry
        else (
          send to_pid (Agent_done (leg, code, note));
          Ok ())
        )
  in
  launch []
