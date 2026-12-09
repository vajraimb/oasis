open Std

module Json = Std.Data.Json

(** Human approval for Claude Code tool calls.

    Claude Code is started with [--permission-prompt-tool
    mcp__oasis__approve] and a per-thread MCP config that points at this
    gateway. When a tool needs permission, Claude calls the MCP tool, which
    blocks until the dashboard (or the iOS app) allows or denies it. The
    approval record lives on the thread, so it is visible in [/api/needs],
    survives a dashboard refresh, and is audited in [threads.json]. *)

let approval_tool = "mcp__oasis__approve"

let mcp_dir = fun (config : Oasis_config.t) ->
  Oasis_agent.absolute (config.Oasis_config.data_dir ^ "/mcp")

let mcp_config_path = fun (config : Oasis_config.t) ~thread_id ->
  if not (Oasis_workspace.valid_id thread_id) then None
  else Some (mcp_dir config ^ "/" ^ thread_id ^ ".json")

let mcp_url = fun (config : Oasis_config.t) ->
  let port = config.Oasis_config.server_port in
  if port <= 0 then None
  else Some ("http://127.0.0.1:" ^ Int.to_string port ^ "/mcp")

(** Writes the per-thread MCP config. It contains no credentials: the agent
    is local, so the gateway's loopback rule already lets it through even
    when a bearer token is configured for remote clients. *)
let write_mcp_config = fun (config : Oasis_config.t) ~thread_id ~agent ->
  match (mcp_config_path config ~thread_id, mcp_url config) with
  | (Some path, Some url) -> (
      match Path.from_string (mcp_dir config) with
      | Error _ -> Error "bad mcp config directory"
      | Ok dir -> (
          match Fs.create_dir_all dir with
          | Error _ -> Error "cannot create mcp config directory"
          | Ok () -> (
              let payload =
                Json.obj
                  [
                    ( "mcpServers",
                      Json.obj
                        [
                          ( "oasis",
                            Json.obj
                              [
                                ("type", Json.string "http");
                                ("url", Json.string url);
                                ( "headers",
                                  Json.obj
                                    [
                                      ("X-Oasis-Thread", Json.string thread_id);
                                      ("X-Oasis-Agent", Json.string agent);
                                    ] );
                              ] );
                        ] );
                  ]
              in
              match Path.from_string path with
              | Error _ -> Error "bad mcp config path"
              | Ok p -> (
                  match Fs.write (Json.to_string payload) p with
                  | Error _ -> Error "cannot write mcp config"
                  | Ok () ->
                      let _ = Fs.set_permissions p (Fs.Permissions.from_mode 0o600) in
                      Ok path))))
  | _ -> Error "approval needs a concrete gateway port and thread id"

(** Only Claude Code exposes this hook today. Other adapters keep their
    configured flags; enabling approvals must not silently change them. *)
let configure_agent = fun (config : Oasis_config.t) ~thread_id (agent : Oasis_agent.agent) ->
  if not config.Oasis_config.approval.Oasis_config.approval_enabled then agent
  else if not (String.equal (Oasis_agent.command_name agent) "claude") then agent
  else if
    not
      (Oasis_agent.adapter_of agent).Oasis_adapter.capabilities.Oasis_adapter.permissions
  then agent
  else
    match write_mcp_config config ~thread_id ~agent:agent.Oasis_agent.name with
    | Error _ -> agent
    | Ok path ->
        Oasis_agent.with_permission_tool agent ~tool:approval_tool ~mcp_config:path

(** What the dashboard shows before the full JSON. The full input is still
    stored, but a command or file path is the useful one-line summary. *)
let summary_of_input = fun ~tool (input : Json.t) ->
  let field name =
    Json.get_field name input |> Option.and_then ~fn:Json.get_string
  in
  let rec pick = function
    | [] -> None
    | name :: rest -> (
        match field name with
        | Some v when not (String.is_empty (String.trim v)) -> Some v
        | _ -> pick rest)
  in
  let names =
    if String.equal tool "Bash" then [ "command" ]
    else if List.any [ "Edit"; "Write"; "Read"; "NotebookEdit" ] ~fn:(String.equal tool) then [ "file_path"; "path" ]
    else if List.any [ "WebFetch"; "WebSearch" ] ~fn:(String.equal tool) then [ "url"; "query" ]
    else if String.equal tool "Task" then [ "description"; "prompt" ]
    else [ "command"; "file_path"; "path"; "url"; "query"; "description" ]
  in
  match pick names with
  | Some v -> Oasis_steps.clip (String.trim v) 1000
  | None -> Oasis_steps.clip (Json.to_string input) 1000

let input_json = fun (input : Json.t) -> Oasis_steps.clip (Json.to_string input) 8000
