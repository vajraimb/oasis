open Std
open Std.Collections

module Json = Std.Data.Json

(** Per-repository rules from [oasis.yaml]. The file is read from the commit a
    worktree is based on, not from the agent's working tree, so an agent cannot
    change the rules that govern its own next turn. Only a small, explicit
    YAML subset is accepted: mappings, sequences of scalars, inline lists and
    quoted strings. Unknown keys are ignored. *)

type t = {
  rp_agent: string;  (** preferred agent for this repository; "" = none *)
  rp_model: string;  (** preferred model; "" = none *)
  rp_workspace_mode: string;  (** "dir" | "worktree" | "auto" | "" = inherit *)
  rp_setup: string list;  (** commands run once after the worktree is created *)
  rp_archive: string list;  (** commands run before the worktree is removed *)
  rp_env: (string * string) list;  (** literal variables added to the agent env *)
  rp_env_passthrough: string list;  (** names inherited from the gateway env *)
  rp_review_ignore: string list;  (** glob patterns hidden from diff/review *)
  rp_review_instructions: string;  (** appended to the review prompt *)
}

let empty = {
  rp_agent = "";
  rp_model = "";
  rp_workspace_mode = "";
  rp_setup = [];
  rp_archive = [];
  rp_env = [];
  rp_env_passthrough = [];
  rp_review_ignore = [];
  rp_review_instructions = "";
}

(* ---------- tiny YAML subset ---------- *)

type node =
  | Scalar of string
  | Seq of string list
  | Table of (string * node) list

type yline = {
  y_indent: int;
  y_text: string;  (** comment-stripped, trimmed *)
  y_raw: string;  (** without indentation, comments preserved *)
  y_num: int;
}

let char_at = fun s i -> String.get_unchecked s ~at:i

let array_of_list = fun items ->
  Array.init ~count:(List.length items) ~fn:(fun i ->
      List.get_unchecked items ~at:i)

let is_space = fun c -> Char.equal c ' ' || Char.equal c '\t'

let strip_comment = fun s ->
  let n = String.length s in
  let rec go i quote =
    if i >= n then s
    else
      let c = char_at s i in
      match quote with
      | Some q ->
          if Char.equal c '\\' && Char.equal q '"' then go (i + 2) quote
          else if Char.equal c q then go (i + 1) None
          else go (i + 1) quote
      | None ->
          if Char.equal c '"' || Char.equal c '\'' then go (i + 1) (Some c)
          else if Char.equal c '#' then
            if i = 0 then String.sub s ~offset:0 ~len:i
            else if is_space (char_at s (i - 1)) then
              String.sub s ~offset:0 ~len:i
            else go (i + 1) None
          else go (i + 1) None
  in
  go 0 None

let parse_lines = fun source ->
  let source =
    if String.starts_with ~prefix:"\239\187\191" source then
      String.sub source ~offset:3 ~len:(String.length source - 3)
    else source
  in
  let arr = array_of_list (String.split ~by:"\n" source) in
  let n = Array.length arr in
  let rec go i acc =
    if i >= n then Ok (array_of_list (List.rev acc))
    else
      let line = Array.get_unchecked arr ~at:i in
      let len = String.length line in
      let rec indent j =
        if j >= len then j
        else if Char.equal (char_at line j) ' ' then indent (j + 1)
        else if Char.equal (char_at line j) '\t' then -1
        else j
      in
      let ind = indent 0 in
      if ind < 0 then
        Error ("line " ^ Int.to_string (i + 1) ^ ": tab indentation is not supported")
      else
        let raw = line in
        let text = String.trim (strip_comment raw) in
        if
          String.is_empty text
          || String.equal text "---"
          || String.equal text "..."
        then go (i + 1) acc
        else
          go (i + 1)
            ({ y_indent = ind; y_text = text; y_raw = raw; y_num = i + 1 } :: acc)
  in
  go 0 []

let starts_dash = fun s ->
  String.equal s "-" || String.starts_with ~prefix:"- " s

(** Splits [key: rest] at the first colon outside quotes. *)
let split_kv = fun s ->
  let n = String.length s in
  let rec go i quote =
    if i >= n then None
    else
      let c = char_at s i in
      match quote with
      | Some q ->
          if Char.equal c '\\' && Char.equal q '"' then go (i + 2) quote
          else if Char.equal c q then go (i + 1) None
          else go (i + 1) quote
      | None ->
          if Char.equal c '"' || Char.equal c '\'' then go (i + 1) (Some c)
          else if Char.equal c ':' then
            let key = String.sub s ~offset:0 ~len:i |> String.trim in
            let rest =
              String.sub s ~offset:(i + 1) ~len:(n - i - 1) |> String.trim
            in
            if String.is_empty key then None else Some (key, rest)
          else go (i + 1) None
  in
  go 0 None

let unescape_double = fun s ->
  let n = String.length s in
  let buf = ref "" in
  let add c = buf := !buf ^ String.make ~len:1 ~char:c in
  let rec go i =
    if i >= n then ()
    else
      let c = char_at s i in
      if Char.equal c '\\' then
        if i + 1 >= n then (
          add c;
          go (i + 1))
        else (
          let d = char_at s (i + 1) in
          (match d with
           | 'n' -> add '\n'
           | 't' -> add '\t'
           | 'r' -> add '\r'
           | '"' -> add '"'
           | '\\' -> add '\\'
           | _ ->
               add '\\';
               add d);
          go (i + 2))
      else (
        add c;
        go (i + 1))
  in
  go 0;
  !buf

let unescape_single = fun s ->
  let n = String.length s in
  let buf = ref "" in
  let add c = buf := !buf ^ String.make ~len:1 ~char:c in
  let rec go i =
    if i >= n then ()
    else if Char.equal (char_at s i) '\'' then
      if i + 1 < n then
        if Char.equal (char_at s (i + 1)) '\'' then (
          add '\'';
          go (i + 2))
        else (
          add '\'';
          go (i + 1))
      else (
        add '\'';
        go (i + 1))
    else (
      add (char_at s i);
      go (i + 1))
  in
  go 0;
  !buf

let parse_scalar = fun raw ->
  let s = String.trim raw in
  let n = String.length s in
  if n >= 2 then
    if
      Char.equal (char_at s 0) '"'
      && Char.equal (char_at s (n - 1)) '"'
    then unescape_double (String.sub s ~offset:1 ~len:(n - 2))
    else if
      Char.equal (char_at s 0) '\''
      && Char.equal (char_at s (n - 1)) '\''
    then unescape_single (String.sub s ~offset:1 ~len:(n - 2))
    else s
  else s

let split_commas = fun s ->
  let n = String.length s in
  let parts = ref [] in
  let start = ref 0 in
  let depth = ref 0 in
  let quote = ref None in
  let flush i =
    let piece = String.sub s ~offset:!start ~len:(i - !start) |> String.trim in
    parts := piece :: !parts;
    start := i + 1
  in
  let rec go i =
    if i >= n then (
      flush n;
      List.rev !parts)
    else
      let c = char_at s i in
      match !quote with
      | Some q ->
          if Char.equal c '\\' && Char.equal q '"' then go (i + 2)
          else if Char.equal c q then (
            quote := None;
            go (i + 1))
          else go (i + 1)
      | None ->
          if Char.equal c '"' || Char.equal c '\'' then (
            quote := Some c;
            go (i + 1))
          else if Char.equal c '[' || Char.equal c '{' then (
            depth := !depth + 1;
            go (i + 1))
          else if Char.equal c ']' || Char.equal c '}' then (
            depth := max 0 (!depth - 1);
            go (i + 1))
          else if Char.equal c ',' && !depth = 0 then (
            flush i;
            go (i + 1))
          else go (i + 1)
  in
  go 0

let parse_inline_list = fun s ->
  let s = String.trim s in
  let n = String.length s in
  if n < 2 then None
  else if
    not (Char.equal (char_at s 0) '[' && Char.equal (char_at s (n - 1)) ']')
  then None
  else
    let inner = String.sub s ~offset:1 ~len:(n - 2) in
    if String.is_empty (String.trim inner) then Some []
    else Some (List.map (split_commas inner) ~fn:parse_scalar)

let collect_block = fun arr i parent_indent style ->
  let n = Array.length arr in
  let rec go j acc min_ind =
    if j >= n then (List.rev acc, j, min_ind)
    else
      let l = Array.get_unchecked arr ~at:j in
      if l.y_indent <= parent_indent then (List.rev acc, j, min_ind)
      else
        let ind =
          if String.is_empty (String.trim l.y_raw) then min_ind
          else min min_ind l.y_indent
        in
        go (j + 1) (l.y_raw :: acc) ind
  in
  let lines, next, min_ind = go i [] 1000000000 in
  let base = if lines = [] then parent_indent + 2 else min_ind in
  let strip line =
    let len = String.length line in
    if len <= base then ""
    else String.sub line ~offset:base ~len:(len - base)
  in
  let text =
    if String.equal style ">" then
      List.map lines ~fn:(fun l -> String.trim (strip l))
      |> List.filter ~fn:(fun l -> not (String.is_empty l))
      |> String.concat " "
    else String.concat "\n" (List.map lines ~fn:strip)
  in
  (String.trim text, next)

let rec parse_node = fun arr i indent ->
  let n = Array.length arr in
  if i >= n then Ok (Table [], i)
  else
    let l = Array.get_unchecked arr ~at:i in
    if l.y_indent < indent then Ok (Table [], i)
    else if l.y_indent > indent then
      Error
        ("line " ^ Int.to_string l.y_num
        ^ ": unexpected indentation (expected "
        ^ Int.to_string indent ^ ")")
    else if starts_dash l.y_text then parse_seq arr i indent
    else parse_table arr i indent

and parse_seq = fun arr i indent ->
  let n = Array.length arr in
  let rec go j acc =
    if j >= n then Ok (Seq (List.rev acc), j)
    else
      let l = Array.get_unchecked arr ~at:j in
      if (not (l.y_indent = indent)) || not (starts_dash l.y_text) then
        Ok (Seq (List.rev acc), j)
      else
        let item =
          if String.equal l.y_text "-" then ""
          else
            String.sub l.y_text ~offset:2
              ~len:(String.length l.y_text - 2)
            |> String.trim
        in
        if String.is_empty item then
          Error ("line " ^ Int.to_string l.y_num ^ ": empty list item")
        else go (j + 1) (parse_scalar item :: acc)
  in
  go i []

and parse_table = fun arr i indent ->
  let n = Array.length arr in
  let rec go j acc =
    if j >= n then Ok (Table (List.rev acc), j)
    else
      let l = Array.get_unchecked arr ~at:j in
      if l.y_indent < indent then Ok (Table (List.rev acc), j)
      else if l.y_indent > indent then
        Error
          ("line " ^ Int.to_string l.y_num
          ^ ": unexpected indentation (expected "
          ^ Int.to_string indent ^ ")")
      else if starts_dash l.y_text then Ok (Table (List.rev acc), j)
      else
        match split_kv l.y_text with
        | None ->
            Error
              ("line " ^ Int.to_string l.y_num
              ^ ": expected key: value")
        | Some (key, rest) ->
            if String.is_empty rest then
              let child_indent =
                if j + 1 < n then
                  let next = Array.get_unchecked arr ~at:(j + 1) in
                  if next.y_indent > indent then next.y_indent else indent + 2
                else indent + 2
              in
              (match parse_node arr (j + 1) child_indent with
               | Error e -> Error e
               | Ok (child, k) -> go k ((key, child) :: acc))
            else if String.equal rest "|" || String.equal rest ">" then
              let text, k = collect_block arr (j + 1) indent rest in
              go k ((key, Scalar text) :: acc)
            else
              let value =
                if String.starts_with ~prefix:"[" rest then
                  match parse_inline_list rest with
                  | Some items -> Seq items
                  | None ->
                      Scalar (parse_scalar rest)
                else Scalar (parse_scalar rest)
              in
              go (j + 1) ((key, value) :: acc)
  in
  go i []

(* ---------- schema ---------- *)

let tbl_of = function Table t -> t | _ -> []

let scalar_of = function Scalar s -> Some s | _ -> None

let seq_of = function
  | Seq l -> Some l
  | Scalar s -> if String.is_empty (String.trim s) then Some [] else Some [ s ]
  | Table _ -> None

let field = fun tbl k ->
  List.find tbl ~fn:(fun (k', _) -> String.equal k k')

let valid_env_key = fun k ->
  let n = String.length k in
  if n = 0 || n > 128 then false
  else
    let first = char_at k 0 in
    let first_ok =
      (first >= 'A' && first <= 'Z')
      || (first >= 'a' && first <= 'z')
      || Char.equal first '_'
    in
    let rec rest i =
      if i >= n then true
      else
        let c = char_at k i in
        ((c >= 'A' && c <= 'Z')
        || (c >= 'a' && c <= 'z')
        || (c >= '0' && c <= '9')
        || Char.equal c '_')
        && rest (i + 1)
    in
    first_ok && rest 1

let denied_env = [
  "PATH";
  "HOME";
  "SHELL";
  "USER";
  "LOGNAME";
  "LD_PRELOAD";
  "LD_LIBRARY_PATH";
  "DYLD_INSERT_LIBRARIES";
  "DYLD_LIBRARY_PATH";
  "BASH_ENV";
  "ENV";
  "PYTHONPATH";
  "NODE_OPTIONS";
  "RUBYOPT";
  "PERL5OPT";
]

let denied_env_key = fun k ->
  List.any denied_env ~fn:(String.equal k)

let valid_workspace_mode = fun s ->
  match String.lowercase_ascii s with
  | "dir" | "worktree" | "auto" -> true
  | _ -> false

let valid_glob = fun p ->
  let p = String.trim p in
  if String.is_empty p || String.length p > 200 then false
  else if String.starts_with ~prefix:"/" p then false
  else
    not
      (List.any (String.split ~by:"/" p) ~fn:(fun seg -> String.equal seg ".."))

let clip = fun s n ->
  if String.length s <= n then s else String.sub s ~offset:0 ~len:n

let parse = fun source ->
  match parse_lines source with
  | Error e -> Error ("oasis.yaml: " ^ e)
  | Ok arr -> (
      match parse_node arr 0 0 with
      | Error e -> Error ("oasis.yaml: " ^ e)
      | Ok (Table root, _) ->
          let errors = ref [] in
          let add e = errors := e :: !errors in
          let agent =
            match field root "agent" with
            | Some (_, Scalar s) -> String.trim s
            | Some (_, Table t) -> (
                match field t "name" with
                | Some (_, Scalar s) -> String.trim s
                | _ -> "")
            | _ -> ""
          in
          let model =
            match field root "agent" with
            | Some (_, Table t) -> (
                match field t "model" with
                | Some (_, Scalar s) -> String.trim s
                | _ -> "")
            | _ -> ""
          in
          if String.length agent > 100 then add "agent.name is too long";
          if String.length model > 200 then add "agent.model is too long";
          let workspace_mode =
            match field root "workspace" with
            | Some (_, Table t) -> (
                match field t "mode" with
                | Some (_, Scalar s) -> String.lowercase_ascii (String.trim s)
                | _ -> "")
            | _ -> ""
          in
          if
            not (String.is_empty workspace_mode)
            && not (valid_workspace_mode workspace_mode)
          then
            add
              ("workspace.mode must be dir, worktree, or auto: "
              ^ workspace_mode);
          let commands = fun key ->
            match field root key with
            | Some (_, node) -> (
                match seq_of node with
                | None -> add (key ^ " must be a list of strings"); []
                | Some items ->
                    let items =
                      List.map items ~fn:String.trim
                      |> List.filter ~fn:(fun s -> not (String.is_empty s))
                    in
                    if List.length items > 20 then
                      add (key ^ " has more than 20 commands");
                    List.for_each items ~fn:(fun cmd ->
                      if String.length cmd > 4000 then
                        add (key ^ " command is too long"));
                    items)
            | None -> []
          in
          let setup = commands "setup" in
          let archive = commands "archive" in
          let env =
            match field root "env" with
            | Some (_, Table t) ->
                List.filter_map t ~fn:(fun (k, v) ->
                  match scalar_of v with
                  | None ->
                      add ("env." ^ k ^ " must be a scalar");
                      None
                  | Some value ->
                      let k = String.trim k in
                      let value = String.trim value in
                      if not (valid_env_key k) then (
                        add ("invalid env key: " ^ k);
                        None)
                      else if denied_env_key k then (
                        add ("env." ^ k ^ " is reserved by Oasis");
                        None)
                      else if String.length value > 2000 then (
                        add ("env." ^ k ^ " is too long");
                        None)
                      else Some (k, value))
            | Some (_, _) ->
                add "env must be a mapping";
                []
            | None -> []
          in
          let env_passthrough =
            match field root "env_passthrough" with
            | Some (_, node) -> (
                match seq_of node with
                | None ->
                    add "env_passthrough must be a list of names";
                    []
                | Some items ->
                    List.filter_map items ~fn:(fun raw ->
                      let k = String.trim raw in
                      if not (valid_env_key k) then (
                        add ("invalid env_passthrough name: " ^ k);
                        None)
                      else if denied_env_key k then (
                        add ("env_passthrough." ^ k ^ " is reserved by Oasis");
                        None)
                      else Some k))
            | None -> []
          in
          let review_ignore, review_instructions =
            match field root "review" with
            | Some (_, Table t) ->
                let ignore =
                  match field t "ignore" with
                  | Some (_, node) -> (
                      match seq_of node with
                      | None ->
                          add "review.ignore must be a list of glob patterns";
                          []
                      | Some items ->
                          List.filter_map items ~fn:(fun raw ->
                            let p = String.trim raw in
                            if not (valid_glob p) then (
                              add ("invalid review.ignore pattern: " ^ p);
                              None)
                            else Some p))
                  | None -> []
                in
                let instructions =
                  match field t "instructions" with
                  | Some (_, Scalar s) -> clip (String.trim s) 4000
                  | _ -> ""
                in
                (ignore, instructions)
            | Some (_, _) ->
                add "review must be a mapping";
                ([], "")
            | None -> ([], "")
          in
          if List.length review_ignore > 100 then
            add "review.ignore has more than 100 patterns";
          if not (List.is_empty !errors) then
            Error
              ("oasis.yaml: " ^ String.concat "; " (List.rev !errors))
          else
            Ok
              {
                rp_agent = agent;
                rp_model = model;
                rp_workspace_mode = workspace_mode;
                rp_setup = setup;
                rp_archive = archive;
                rp_env = env;
                rp_env_passthrough = env_passthrough;
                rp_review_ignore = review_ignore;
                rp_review_instructions = review_instructions;
              }
      | Ok _ -> Error "oasis.yaml: root must be a mapping")

(* ---------- glob matching for review.ignore ---------- *)

let glob_match = fun pattern path ->
  let pattern =
    if String.ends_with ~suffix:"/" pattern then pattern ^ "**" else pattern
  in
  let match_here p s =
    let pn = String.length p and sn = String.length s in
    let rec go pi si =
      if pi >= pn then si >= sn
      else
        let c = char_at p pi in
        if Char.equal c '*' then
          if pi + 1 < pn then
            if Char.equal (char_at p (pi + 1)) '*' then
              let rec try_k k =
                if k > sn then false
                else if go (pi + 2) k then true
                else try_k (k + 1)
              in
              try_k si
            else
              let rec try_k k =
                if k > sn then false
                else if go (pi + 1) k then true
                else if k >= sn then false
                else if Char.equal (char_at s k) '/' then false
                else try_k (k + 1)
              in
              try_k si
          else
            let rec try_k k =
              if k > sn then false
              else if go (pi + 1) k then true
              else if k >= sn then false
              else if Char.equal (char_at s k) '/' then false
              else try_k (k + 1)
            in
            try_k si
        else if Char.equal c '?' then
          if si >= sn then false
          else if Char.equal (char_at s si) '/' then false
          else go (pi + 1) (si + 1)
        else if si >= sn then false
        else if Char.equal c (char_at s si) then go (pi + 1) (si + 1)
        else false
    in
    go 0 0
  in
  let path =
    let path = String.trim path in
    if String.starts_with ~prefix:"./" path then
      String.sub path ~offset:2 ~len:(String.length path - 2)
    else path
  in
  if String.contains pattern "/" then match_here pattern path
  else
    let base =
      match List.rev (String.split ~by:"/" path) with
      | b :: _ -> b
      | [] -> path
    in
    match_here pattern base

let path_ignored = fun patterns path ->
  List.any patterns ~fn:(fun p -> glob_match p path)

(* ---------- persistence ---------- *)

let string_list_json = fun items ->
  Json.array (List.map items ~fn:Json.string)

let rules_json = fun ~mask_env (t : t) ->
  Json.obj
    [
      ("agent", Json.string t.rp_agent);
      ("model", Json.string t.rp_model);
      ("workspace_mode", Json.string t.rp_workspace_mode);
      ("setup", string_list_json t.rp_setup);
      ("archive", string_list_json t.rp_archive);
      ( "env",
        Json.obj
          (List.map t.rp_env ~fn:(fun (k, v) ->
               (k, Json.string (if mask_env then "***" else v)))) );
      ("env_passthrough", string_list_json t.rp_env_passthrough);
      ("review_ignore", string_list_json t.rp_review_ignore);
      ("review_instructions", Json.string t.rp_review_instructions);
    ]

(** Safe form for [/api/thread] and [/api/workspace/repo]: env keys are
    visible, values are not. *)
let to_json = fun (t : t) -> rules_json ~mask_env:true t

(** Full form for [threads.json], so a restart keeps the values. *)
let to_storage_json = fun (t : t) -> rules_json ~mask_env:false t

let of_json = fun (j : Json.t) ->
  let s k =
    Json.get_field k j |> Option.and_then ~fn:Json.get_string
    |> Option.unwrap_or ~default:""
  in
  let list k =
    Json.get_field k j |> Option.and_then ~fn:Json.get_array
    |> Option.unwrap_or ~default:[]
    |> List.filter_map ~fn:Json.get_string
  in
  {
    rp_agent = s "agent";
    rp_model = s "model";
    rp_workspace_mode = s "workspace_mode";
    rp_setup = list "setup";
    rp_archive = list "archive";
    rp_env =
      Json.get_field "env" j |> Option.and_then ~fn:Json.get_object
      |> Option.unwrap_or ~default:[]
      |> List.filter_map ~fn:(fun (k, v) ->
             Json.get_string v |> Option.map ~fn:(fun x -> (k, x)));
    rp_env_passthrough = list "env_passthrough";
    rp_review_ignore = list "review_ignore";
    rp_review_instructions = s "review_instructions";
  }

let is_empty = fun (t : t) ->
  String.is_empty t.rp_agent
  && String.is_empty t.rp_model
  && String.is_empty t.rp_workspace_mode
  && List.is_empty t.rp_setup
  && List.is_empty t.rp_archive
  && List.is_empty t.rp_env
  && List.is_empty t.rp_env_passthrough
  && List.is_empty t.rp_review_ignore
  && String.is_empty t.rp_review_instructions
