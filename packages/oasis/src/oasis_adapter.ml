open Std
open Std.Collections

(** Per-CLI adapter capabilities and quota detection.

    Oasis already drives a dozen local agent CLIs. They differ in what their
    stdout can tell us: structured events, a resumable session id, token
    usage, a permission hook, or a quota/reset notice. This module is the one
    place that says which of those a CLI supports, and the one place that
    reads a quota reset time out of its output.

    Quota detection is deliberately narrow. Only CLIs whose adapter says
    [quota_reset] are inspected, and only strong quota markers count. A silent
    timeout, a 429 without a quota word, or a Spark-backed CLI losing its
    connection is not a subscription quota and must not be parked here. *)

module Json = Std.Data.Json

type capabilities = {
  structured_events: bool;
  resume: bool;
  permissions: bool;
  model_select: bool;
  usage: bool;
  quota_reset: bool;
  hooks: bool;
}

type quota = {
  until_ms: int;
  known_reset: bool;  (** the CLI printed a reset time we could parse *)
  reset_text: string;
  message: string;
}

type adapter = {
  id: string;
  command: string;  (** canonical command name used for event parsing *)
  resume_args: string list;
  capabilities: capabilities;
  quota_markers: string list;
  parse_line: string -> Json.t list option;
  session_id_of_line: string -> string option;
  quota_of_text: now_ms:int -> tz_offset_min:int -> string -> quota option;
  question_of_line: string -> string option;
}

let all_false =
  {
    structured_events = false;
    resume = false;
    permissions = false;
    model_select = false;
    usage = false;
    quota_reset = false;
    hooks = false;
  }

let capabilities_json = fun (c : capabilities) ->
  Json.obj
    [
      ("structured_events", Json.bool c.structured_events);
      ("resume", Json.bool c.resume);
      ("permissions", Json.bool c.permissions);
      ("model_select", Json.bool c.model_select);
      ("usage", Json.bool c.usage);
      ("quota_reset", Json.bool c.quota_reset);
      ("hooks", Json.bool c.hooks);
    ]

let adapter_json = fun (a : adapter) ->
  Json.obj
    [
      ("id", Json.string a.id);
      ("capabilities", capabilities_json a.capabilities);
      ("resume_args", Json.array (List.map a.resume_args ~fn:Json.string));
    ]

let basename = fun command ->
  match String.split ~by:"/" command |> List.rev |> List.head with
  | Some b -> b
  | None -> command

(* ---------- dates ---------- *)

let day_ms = 86_400_000

let hour_ms = 3_600_000

let minute_ms = 60_000

let default_park_ms = 30 * minute_ms

let is_digit = fun c -> c >= '0' && c <= '9'

let read_int = fun s ~pos ~len ->
  if pos < 0 || len <= 0 || pos + len > String.length s then None
  else
    let rec go i acc =
      if i = len then Some acc
      else
        let c = String.get_unchecked s ~at:(pos + i) in
        if is_digit c then go (i + 1) ((acc * 10) + Char.code c - 48) else None
    in
    go 0 0

let find_sub = fun haystack needle ->
  let n = String.length haystack and m = String.length needle in
  if m = 0 then Some 0
  else
    let rec go i =
      if i + m > n then None
      else if String.equal (String.sub haystack ~offset:i ~len:m) needle then Some i
      else go (i + 1)
    in
    go 0

let contains_ci = fun haystack needle ->
  let h = String.lowercase_ascii haystack and n = String.lowercase_ascii needle in
  Option.is_some (find_sub h n)

let clip = Oasis_steps.clip

let civil = Oasis_signals.civil_of_days

let days_of_civil = Oasis_signals.days_of_civil

(** [2026-12-09T15:00:00Z] or [2026-12-09 15:00:00+08:00] at [i]. *)
let iso_at = fun s ~tz_offset_min i ->
  let n = String.length s in
  if i + 16 > n then None
  else
    match
      ( read_int s ~pos:i ~len:4,
        read_int s ~pos:(i + 5) ~len:2,
        read_int s ~pos:(i + 8) ~len:2 )
    with
    | (Some y, Some mo, Some d)
      when String.equal (String.sub s ~offset:(i + 4) ~len:1) "-"
           && String.equal (String.sub s ~offset:(i + 7) ~len:1) "-"
           && (String.equal (String.sub s ~offset:(i + 10) ~len:1) "T"
              || String.equal (String.sub s ~offset:(i + 10) ~len:1) " ")
           && String.equal (String.sub s ~offset:(i + 13) ~len:1) ":" -> (
        match (read_int s ~pos:(i + 11) ~len:2, read_int s ~pos:(i + 14) ~len:2) with
        | (Some h, Some mi) ->
            let after = i + 16 in
            let sec, after =
              if after + 2 < n then
                if String.equal (String.sub s ~offset:after ~len:1) ":" then
                  match read_int s ~pos:(after + 1) ~len:2 with
                  | Some sec -> (sec, after + 3)
                  | None -> (0, after)
                else (0, after)
              else (0, after)
            in
            let tz =
              if after < n then
                let c = String.sub s ~offset:after ~len:1 in
                if String.equal c "Z" || String.equal c "z" then Some 0
                else if (String.equal c "+" || String.equal c "-") && after + 5 < n then
                  match (read_int s ~pos:(after + 1) ~len:2, read_int s ~pos:(after + 4) ~len:2) with
                  | (Some th, Some tm) ->
                      let sign = if String.equal c "-" then -1 else 1 in
                      Some (sign * ((th * 60) + tm))
                  | _ -> None
                else None
              else None
            in
            if mo >= 1 && mo <= 12 && d >= 1 && d <= 31 && h <= 23 && mi <= 59 && sec <= 59 then
              let days = days_of_civil ~y ~m:mo ~d in
              let local = (days * day_ms) + (h * hour_ms) + (mi * minute_ms) + (sec * 1000) in
              Some (local - ((Option.unwrap_or tz ~default:tz_offset_min) * minute_ms))
            else None
        | _ -> None)
    | _ -> None

let iso_in = fun s ~tz_offset_min ->
  let n = String.length s in
  let rec go i =
    if i + 16 > n then None
    else if is_digit (String.get_unchecked s ~at:i) then
      match iso_at s ~tz_offset_min i with Some _ as hit -> hit | None -> go (i + 1)
    else go (i + 1)
  in
  go 0

(** Claude's [usage limit reached|1730000000] form, or a 10/13 digit epoch. *)
let epoch_in = fun s ->
  let parts = String.split ~by:"|" s in
  match List.rev parts with
  | last :: _ -> (
      let t = String.trim last in
      let n = String.length t in
      if n = 10 then
        match read_int t ~pos:0 ~len:10 with Some v -> Some (v * 1000) | None -> None
      else if n = 13 then read_int t ~pos:0 ~len:13
      else None)
  | [] -> None

let relative_unit = fun unit ->
  match String.lowercase_ascii unit with
  | "h" | "hr" | "hrs" | "hour" | "hours" -> Some hour_ms
  | "m" | "min" | "mins" | "minute" | "minutes" -> Some minute_ms
  | "s" | "sec" | "secs" | "second" | "seconds" -> Some 1000
  | "d" | "day" | "days" -> Some day_ms
  | _ -> None

(** [in 2 hours], [try again in 30 minutes], [in 1h 20m]. *)
let relative_in = fun s ~now_ms ->
  let lower = String.lowercase_ascii s in
  let markers = [ " in "; "after "; "try again in "; "resets in "; "reset in "; "available in " ] in
  let starts =
    List.filter_map markers ~fn:(fun m ->
      match find_sub lower m with Some i -> Some (i + String.length m) | None -> None)
  in
  match List.sort starts ~compare:Int.compare |> List.head with
  | None -> None
  | Some start ->
      let n = String.length lower in
      let rec skip i =
        if i < n then
          let c = String.get_unchecked lower ~at:i in
          if c = ' ' || c = ',' || c = ';' || c = '(' then skip (i + 1) else i
        else i
      in
      let rec scan i total =
        let i = skip i in
        if i >= n then total
        else
          let rec digits j =
            if j < n then
              if is_digit (String.get_unchecked lower ~at:j) then digits (j + 1) else j
            else j
          in
          let j = digits i in
          if j = i then total
          else
            let num =
              match read_int lower ~pos:i ~len:(j - i) with Some v -> v | None -> 0
            in
            let k = skip j in
            let rec letters l =
              if l < n then
                let c = String.get_unchecked lower ~at:l in
                if (c >= 'a' && c <= 'z') then letters (l + 1) else l
              else l
            in
            let l = letters k in
            if l = k then total
            else
              match relative_unit (String.sub lower ~offset:k ~len:(l - k)) with
              | Some unit -> scan l (total + (num * unit))
              | None -> total
      in
      let total = scan start 0 in
      if total > 0 then Some (now_ms + total) else None

let month_of_name = fun name ->
  match String.lowercase_ascii name with
  | "jan" | "january" -> Some 1
  | "feb" | "february" -> Some 2
  | "mar" | "march" -> Some 3
  | "apr" | "april" -> Some 4
  | "may" -> Some 5
  | "jun" | "june" -> Some 6
  | "jul" | "july" -> Some 7
  | "aug" | "august" -> Some 8
  | "sep" | "sept" | "september" -> Some 9
  | "oct" | "october" -> Some 10
  | "nov" | "november" -> Some 11
  | "dec" | "december" -> Some 12
  | _ -> None

let month_names =
  [
    "january"; "february"; "march"; "april"; "may"; "june"; "july"; "august";
    "september"; "october"; "november"; "december"; "jan"; "feb"; "mar"; "apr";
    "jun"; "jul"; "aug"; "sep"; "sept"; "oct"; "nov"; "dec";
  ]

(** Clock time [3pm], [3:00 PM], [15:00] starting at [i]. Returns
    (hour, minute, had_ampm, end). *)
let clock_at = fun s i ->
  let n = String.length s in
  let rec digits j =
    if j < n then
      if is_digit (String.get_unchecked s ~at:j) then digits (j + 1) else j
    else j
  in
  let j = digits i in
  if j = i || j - i > 2 then None
  else
    match read_int s ~pos:i ~len:(j - i) with
    | None -> None
    | Some h ->
        let after, minute =
          if j < n then
            if String.equal (String.sub s ~offset:j ~len:1) ":" then
              match read_int s ~pos:(j + 1) ~len:2 with
              | Some mi -> (j + 3, mi)
              | None -> (j, 0)
            else (j, 0)
          else (j, 0)
        in
        let rec skip_spaces i =
          if i < n then
            if String.equal (String.sub s ~offset:i ~len:1) " " then skip_spaces (i + 1) else i
          else i
        in
        let k = skip_spaces after in
        let ampm =
          if k + 1 < n then
            let two = String.lowercase_ascii (String.sub s ~offset:k ~len:2) in
            if String.equal two "am" then Some `Am
            else if String.equal two "pm" then Some `Pm
            else None
          else None
        in
        let had_ampm = Option.is_some ampm in
        if (not had_ampm) && j = after then None
        else Some (h, minute, ampm, (if had_ampm then k + 2 else after))

(** Local clock time on the local day of [now_ms], converted to UTC ms.
    [next_clock] picks the next occurrence (today or tomorrow) when no am/pm
    is printed, so "resets at 3:00" at 1pm means 3pm, not 3am. *)
let clock_to_ms = fun ~now_ms ~tz_offset_min ~hour ~minute ~ampm ~next_clock ->
  let local_now = now_ms + (tz_offset_min * minute_ms) in
  let local_day = local_now / day_ms in
  let (y, m, d) = civil local_day in
  let base = (days_of_civil ~y ~m ~d * day_ms) + (hour * hour_ms) + (minute * minute_ms) in
  let candidates =
    match ampm with
    | Some `Pm -> if hour < 12 then [ base + (12 * hour_ms) ] else [ base ]
    | Some `Am -> if hour = 12 then [ base ] else [ base ]
    | None ->
        if hour >= 12 then [ base ]
        else if next_clock then [ base; base + (12 * hour_ms) ]
        else [ base ]
  in
  let to_utc local = local - (tz_offset_min * minute_ms) in
  let future =
    List.map candidates ~fn:to_utc
    |> List.filter ~fn:(fun t -> t > now_ms)
    |> List.sort ~compare:Int.compare
  in
  match future with
  | t :: _ -> t
  | [] -> to_utc (base + day_ms)

let clock_in = fun s ~now_ms ~tz_offset_min ->
  let n = String.length s in
  let rec go i =
    if i >= n then None
    else if is_digit (String.get_unchecked s ~at:i) then
      match clock_at s i with
      | Some (h, mi, ampm, _) when h <= 23 && mi <= 59 ->
          Some (clock_to_ms ~now_ms ~tz_offset_min ~hour:h ~minute:mi ~ampm ~next_clock:true)
      | _ -> go (i + 1)
    else go (i + 1)
  in
  go 0

(** [Dec 10 at 3pm] / [December 10, 2026 3:00 PM]. *)
let month_day_in = fun s ~now_ms ~tz_offset_min ->
  let lower = String.lowercase_ascii s in
  let hits =
    List.filter_map month_names ~fn:(fun name ->
      match find_sub lower name with
      | None -> None
      | Some i -> (
          match month_of_name name with
          | None -> None
          | Some m ->
              let after = i + String.length name in
              let n = String.length lower in
              let rec skip j =
                if j < n then
                  let c = String.get_unchecked lower ~at:j in
                  if c = ' ' || c = ',' then skip (j + 1) else j
                else j
              in
              let j = skip after in
              let rec digits k =
                if k < n then
                  if is_digit (String.get_unchecked lower ~at:k) then digits (k + 1) else k
                else k
              in
              let k = digits j in
              match read_int lower ~pos:j ~len:(k - j) with
              | Some d when d >= 1 && d <= 31 ->
                  let after_day = skip k in
                  let year =
                    if after_day + 4 <= n then read_int lower ~pos:after_day ~len:4 else None
                  in
                  let after_year =
                    match year with Some _ -> skip (after_day + 4) | None -> after_day
                  in
                  let clock_start =
                    match find_sub lower "at " with
                    | Some a when a >= after_year -> Some (a + 3)
                    | _ -> Some after_year
                  in
                  let time =
                    match clock_start with
                    | None -> None
                    | Some start -> (
                        match clock_at lower start with
                        | Some (h, mi, ampm, _) -> Some (h, mi, ampm)
                        | None -> None)
                  in
                  let (h, mi, ampm) =
                    match time with Some t -> t | None -> (0, 0, None)
                  in
                  let local_now = now_ms + (tz_offset_min * minute_ms) in
                  let (cy, _, _) = civil (local_now / day_ms) in
                  let y = match year with Some y -> y | None -> cy in
                  let base =
                    (days_of_civil ~y ~m ~d * day_ms) + (h * hour_ms) + (mi * minute_ms)
                  in
                  let local =
                    match ampm with
                    | Some `Pm -> if h < 12 then base + (12 * hour_ms) else base
                    | Some `Am -> base
                    | None -> base
                  in
                  let utc = local - (tz_offset_min * minute_ms) in
                  let utc =
                    if Option.is_none year && utc <= now_ms then
                      utc + (365 * day_ms)
                    else utc
                  in
                  Some utc
              | _ -> None))
  in
  match List.sort hits ~compare:Int.compare |> List.head with
  | Some t -> Some t
  | None -> None

(** Best-effort reset time. Returns (until_ms, printed_text). *)
let reset_in = fun s ~now_ms ~tz_offset_min ->
  match iso_in s ~tz_offset_min with
  | Some t -> Some (t, "iso")
  | None -> (
      match epoch_in s with
      | Some t -> Some (t, "epoch")
      | None -> (
          match month_day_in s ~now_ms ~tz_offset_min with
          | Some t -> Some (t, "month-day")
          | None -> (
              match relative_in s ~now_ms with
              | Some t -> Some (t, "relative")
              | None -> (
                  match clock_in s ~now_ms ~tz_offset_min with
                  | Some t -> Some (t, "clock")
                  | None -> None))))

(* ---------- session ids ---------- *)

(** The CLI session id a stdout line announces ([session_id] for claude,
    cursor-agent, gemini, pie; [sessionId] for grok). *)
let session_id_of_line = fun (line : string) ->
  if not (String.contains line "ession") then None
  else
    match Json.from_string line with
    | Error _ -> None
    | Ok j -> (
        let field k = Json.get_field k j |> Option.and_then ~fn:Json.get_string in
        match field "session_id" with
        | Some s when not (String.is_empty s) -> Some s
        | _ -> (
            match field "sessionId" with
            | Some s when not (String.is_empty s) -> Some s
            | _ -> None))

(** A question tool call the user could answer. Oasis gates go through the
    MCP tool instead; this is only used to report the capability. *)
let question_of_line = fun (line : string) ->
  match Json.from_string line with
  | Error _ -> None
  | Ok j -> (
      match Json.get_field "message" j |> Option.and_then ~fn:(fun m -> Json.get_field "content" m) |> Option.and_then ~fn:Json.get_array with
      | None -> None
      | Some blocks ->
          List.filter_map blocks ~fn:(fun b ->
            match Json.get_field "type" b |> Option.and_then ~fn:Json.get_string with
            | Some "tool_use" -> (
                match Json.get_field "name" b |> Option.and_then ~fn:Json.get_string with
                | Some ("AskUserQuestion" | "ask_user" | "oasis_ask_user") -> (
                    match Json.get_field "input" b |> Option.and_then ~fn:(fun i -> Json.get_field "question" i) |> Option.and_then ~fn:Json.get_string with
                    | Some q when not (String.is_empty (String.trim q)) -> Some q
                    | _ -> None)
                | _ -> None)
            | _ -> None)
          |> List.head)

(* ---------- built-in adapters ---------- *)

let quota_markers_claude =
  [ "usage limit"; "limit reached"; "5-hour limit"; "weekly limit"; "out of usage"; "claude ai usage limit" ]

let quota_markers_codex =
  [ "usage limit"; "limit reached"; "out of credits"; "quota" ]

let quota_markers_cursor =
  [ "usage limit"; "limit reached"; "reached your limit" ]

let quota_markers_gemini =
  [ "quota exceeded"; "resource_exhausted"; "quota will reset"; "rate limit exceeded"; "quota" ]

let default_resume_args = function
  | "claude" | "cursor-agent" | "gemini" | "grok" | "codebuddy" | "pie" -> [ "--resume"; "{session}" ]
  | "kimi" -> [ "--session"; "{session}" ]
  | "dsh" -> [ "--session-id"; "{session}" ]
  | _ -> []

let quota_of_text_raw = fun ~now_ms ~tz_offset_min ~markers text ->
  let lower = String.lowercase_ascii text in
  if not (List.any markers ~fn:(fun m -> Option.is_some (find_sub lower m))) then None
  else
    match reset_in text ~now_ms ~tz_offset_min with
    | Some (until_ms, reset_text) ->
        Some
          {
            until_ms = max until_ms (now_ms + 1000);
            known_reset = true;
            reset_text;
            message = clip text 500;
          }
    | None ->
        Some
          {
            until_ms = now_ms + default_park_ms;
            known_reset = false;
            reset_text = "";
            message = clip text 500;
          }

let adapter_of_id = fun id ->
  let base =
    match id with
    | "claude" ->
        {
          id = "claude";
          command = "claude";
          resume_args = default_resume_args "claude";
          capabilities =
            {
              structured_events = true;
              resume = true;
              permissions = true;
              model_select = true;
              usage = true;
              quota_reset = true;
              hooks = true;
            };
          quota_markers = quota_markers_claude;
          parse_line = (fun line -> Oasis_steps.parse ~command:"claude" line);
          session_id_of_line;
          quota_of_text = (fun ~now_ms ~tz_offset_min text -> quota_of_text_raw ~now_ms ~tz_offset_min ~markers:quota_markers_claude text);
          question_of_line;
        }
    | "cursor-agent" ->
        {
          id = "cursor-agent";
          command = "cursor-agent";
          resume_args = default_resume_args "cursor-agent";
          capabilities =
            {
              structured_events = true;
              resume = true;
              permissions = true;
              model_select = true;
              usage = true;
              quota_reset = true;
              hooks = false;
            };
          quota_markers = quota_markers_cursor;
          parse_line = (fun line -> Oasis_steps.parse ~command:"cursor-agent" line);
          session_id_of_line;
          quota_of_text = (fun ~now_ms ~tz_offset_min text -> quota_of_text_raw ~now_ms ~tz_offset_min ~markers:quota_markers_cursor text);
          question_of_line;
        }
    | "gemini" ->
        {
          id = "gemini";
          command = "gemini";
          resume_args = default_resume_args "gemini";
          capabilities =
            {
              structured_events = true;
              resume = true;
              permissions = true;
              model_select = true;
              usage = true;
              quota_reset = true;
              hooks = false;
            };
          quota_markers = quota_markers_gemini;
          parse_line = (fun line -> Oasis_steps.parse ~command:"gemini" line);
          session_id_of_line;
          quota_of_text = (fun ~now_ms ~tz_offset_min text -> quota_of_text_raw ~now_ms ~tz_offset_min ~markers:quota_markers_gemini text);
          question_of_line;
        }
    | "codex" ->
        {
          id = "codex";
          command = "codex";
          resume_args = [];
          capabilities =
            {
              structured_events = false;
              resume = true;
              permissions = true;
              model_select = true;
              usage = true;
              quota_reset = true;
              hooks = false;
            };
          quota_markers = quota_markers_codex;
          parse_line = (fun line -> Oasis_steps.parse ~command:"codex" line);
          session_id_of_line;
          quota_of_text = (fun ~now_ms ~tz_offset_min text -> quota_of_text_raw ~now_ms ~tz_offset_min ~markers:quota_markers_codex text);
          question_of_line;
        }
    | "kimi" ->
        {
          id = "kimi";
          command = "kimi";
          resume_args = default_resume_args "kimi";
          capabilities =
            {
              structured_events = true;
              resume = true;
              permissions = true;
              model_select = false;
              usage = false;
              quota_reset = false;
              hooks = false;
            };
          quota_markers = [];
          parse_line = (fun line -> Oasis_steps.parse ~command:"kimi" line);
          session_id_of_line;
          quota_of_text = (fun ~now_ms:_ ~tz_offset_min:_ _ -> None);
          question_of_line;
        }
    | "grok" ->
        {
          id = "grok";
          command = "grok";
          resume_args = default_resume_args "grok";
          capabilities =
            {
              structured_events = true;
              resume = true;
              permissions = true;
              model_select = false;
              usage = true;
              quota_reset = false;
              hooks = false;
            };
          quota_markers = [];
          parse_line = (fun line -> Oasis_steps.parse ~command:"grok" line);
          session_id_of_line;
          quota_of_text = (fun ~now_ms:_ ~tz_offset_min:_ _ -> None);
          question_of_line;
        }
    | "dsh" ->
        {
          id = "dsh";
          command = "dsh";
          resume_args = default_resume_args "dsh";
          capabilities =
            {
              structured_events = true;
              resume = true;
              permissions = false;
              model_select = false;
              usage = false;
              quota_reset = false;
              hooks = false;
            };
          quota_markers = [];
          parse_line = (fun line -> Oasis_steps.parse ~command:"dsh" line);
          session_id_of_line;
          quota_of_text = (fun ~now_ms:_ ~tz_offset_min:_ _ -> None);
          question_of_line;
        }
    | "zcode" ->
        {
          id = "zcode";
          command = "zcode";
          resume_args = [];
          capabilities =
            {
              structured_events = false;
              resume = false;
              permissions = true;
              model_select = false;
              usage = false;
              quota_reset = false;
              hooks = false;
            };
          quota_markers = [];
          parse_line = (fun line -> Oasis_steps.parse ~command:"zcode" line);
          session_id_of_line;
          quota_of_text = (fun ~now_ms:_ ~tz_offset_min:_ _ -> None);
          question_of_line;
        }
    | "pie" ->
        {
          id = "pie";
          command = "pie";
          resume_args = default_resume_args "pie";
          capabilities =
            {
              structured_events = true;
              resume = true;
              permissions = true;
              model_select = true;
              usage = true;
              quota_reset = false;
              hooks = false;
            };
          quota_markers = [];
          parse_line = (fun line -> Oasis_steps.parse ~command:"pie" line);
          session_id_of_line;
          quota_of_text = (fun ~now_ms:_ ~tz_offset_min:_ _ -> None);
          question_of_line;
        }
    | "codebuddy" ->
        {
          id = "codebuddy";
          command = "codebuddy";
          resume_args = default_resume_args "codebuddy";
          capabilities =
            {
              structured_events = false;
              resume = true;
              permissions = true;
              model_select = false;
              usage = false;
              quota_reset = false;
              hooks = false;
            };
          quota_markers = [];
          parse_line = (fun line -> Oasis_steps.parse ~command:"codebuddy" line);
          session_id_of_line;
          quota_of_text = (fun ~now_ms:_ ~tz_offset_min:_ _ -> None);
          question_of_line;
        }
    | _ ->
        {
          id = "generic";
          command = id;
          resume_args = [];
          capabilities = all_false;
          quota_markers = [];
          parse_line = (fun line -> Oasis_steps.parse ~command:id line);
          session_id_of_line;
          quota_of_text = (fun ~now_ms:_ ~tz_offset_min:_ _ -> None);
          question_of_line;
        }
  in
  base

let canonical_id = fun command ->
  match basename command with
  | "claude" | "claude_code" -> "claude"
  | "cursor-agent" | "cursor" -> "cursor-agent"
  | "gemini" | "gemini_cli" -> "gemini"
  | "codex" | "codex_cli" -> "codex"
  | "kimi" | "kimi_cli" -> "kimi"
  | "grok" | "grok_cli" -> "grok"
  | "dsh" | "deepseek_harness" -> "dsh"
  | "zcode" | "zcode.cjs" | "zcode-oasis" -> "zcode"
  | "pie" -> "pie"
  | "codebuddy" | "workbuddy" -> "codebuddy"
  | _ -> "generic"

(** Build the adapter for one agent. [override] names a built-in adapter for
    a wrapper command; [resume_args] is the config override. *)
let for_command = fun ~override ~resume_args command ->
  let id =
    if not (String.is_empty (String.trim override)) then
      canonical_id override
    else canonical_id command
  in
  let base = adapter_of_id id in
  let ra = if List.is_empty resume_args then base.resume_args else resume_args in
  {
    base with
    resume_args = ra;
    capabilities =
      {
        base.capabilities with
        resume = base.capabilities.resume || not (List.is_empty ra);
      };
  }

(* ---------- local timezone ---------- *)

let tz_cache = ref None

let parse_tz = fun s ->
  let s = String.trim s in
  let n = String.length s in
  if n >= 5 then
    let c = String.sub s ~offset:0 ~len:1 in
    if String.equal c "+" || String.equal c "-" then
      match (read_int s ~pos:1 ~len:2, read_int s ~pos:3 ~len:2) with
      | (Some h, Some m) ->
          let sign = if String.equal c "-" then -1 else 1 in
          Some (sign * ((h * 60) + m))
      | _ -> None
    else None
  else None

(** Offset of the machine's local timezone from UTC, in minutes east. Cached;
    only consulted when a quota line prints a bare clock time. *)
let local_tz_offset_min = fun () ->
  match !tz_cache with
  | Some v -> v
  | None ->
      let v =
        let stdio =
          {
            Process.stdin = Process.Stdin.Null;
            stdout = Process.Stdout.Pipe;
            stderr = Process.Stderr.Null;
          }
        in
        match Process.spawn ~program:"/bin/date" ~args:[| "+%z" |] ~stdio () with
        | Error _ -> 0
        | Ok p ->
            let buf = IO.Bytes.create ~size:16 in
            let n =
              match Process.stdout p with
              | None -> 0
              | Some file -> (
                  match Kernel.Fs.File.read file buf ~pos:0 ~len:16 with
                  | Ok n -> n
                  | _ -> 0)
            in
            let s = IO.Bytes.to_string buf |> fun s -> String.sub s ~offset:0 ~len:n in
            let _ = Oasis_proc.reap_close p in
            (match parse_tz s with Some v -> v | None -> 0)
      in
      tz_cache := Some v;
      v
