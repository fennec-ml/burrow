type value = Scalar of string | Map of (string * value) list | List | Nothing

let wrong line fmt = Printf.ksprintf (fun why -> Options.wrong "Error parsing YAML config file: line %d: %s" line why) fmt

(* ---- pieces of a line ---------------------------------------------------------------------------------- *)

let is_space c = c = ' ' || c = '\t' || c = '\r'

(* where [part] is in a text, from there on *)
let rec place part text at =
  if at + String.length part > String.length text then None
  else if String.sub text at (String.length part) = part then Some at
  else place part text (at + 1)

let from text at = String.sub text at (String.length text - at)

(* where what stands in quotes ends *)
let rec closing text quote at =
  if at >= String.length text then None
  else if text.[at] = '\\' && quote = '"' then closing text quote (at + 2)
  else if text.[at] <> quote then closing text quote (at + 1)
  else if quote = '\'' && at + 1 < String.length text && text.[at + 1] = '\'' then closing text quote (at + 2)
  else Some at

(* the line up to where a comment begins *)
let without_comment line =
  let rec go at =
    if at >= String.length line then line
    else
      match line.[at] with
      | '#' when at = 0 || is_space line.[at - 1] -> String.sub line 0 at
      | ('"' | '\'') as quote -> ( match closing line quote (at + 1) with Some last -> go (last + 1) | None -> line)
      | _ -> go (at + 1)
  in
  go 0

(* a quote within single ones is written twice *)
let rec single text = match place "''" text 0 with Some at -> String.sub text 0 (at + 1) ^ single (from text (at + 2)) | None -> text

let unquoted number text =
  if text.[0] = '\'' then single (String.sub text 1 (String.length text - 2))
  else match Ejson.of_string text with Bson.String s -> s | _ | (exception _) -> wrong number "%s is not a text" text

(* ---- what stands in braces, as in JSON -------------------------------------------------------------------- *)

let flow number text =
  let length = String.length text in
  let rec skip at = if at < length && (is_space text.[at] || text.[at] = '\n') then skip (at + 1) else at in
  let scalar at stops =
    let at = skip at in
    if at < length && (text.[at] = '"' || text.[at] = '\'') then
      match closing text text.[at] (at + 1) with
      | Some last -> (Scalar (unquoted number (String.sub text at (last - at + 1))), skip (last + 1))
      | None -> wrong number "a quote that does not end"
    else
      let rec last at = if at < length && not (String.contains stops text.[at]) then last (at + 1) else at in
      let until = last at in
      (Scalar (String.trim (String.sub text at (until - at))), until)
  in
  let rec value at =
    let at = skip at in
    if at < length && text.[at] = '{' then fields [] (skip (at + 1))
    else if at < length && text.[at] = '[' then
      match String.index_from_opt text at ']' with Some last -> (List, skip (last + 1)) | None -> wrong number "a list that does not end"
    else scalar at ",}\n"
  and fields found at =
    if at >= length then wrong number "a brace that does not end"
    else if text.[at] = '}' then (Map (List.rev found), skip (at + 1))
    else if text.[at] = ',' then fields found (skip (at + 1))
    else
      match scalar at ":" with
      | Scalar key, at when at < length && text.[at] = ':' -> let v, at = value (at + 1) in fields ((key, v) :: found) (skip at)
      | _ -> wrong number "a name without a value"
  in
  match value 0 with v, at when at >= length -> v | _, at -> wrong number "nothing was expected before \"%s\"" (String.sub text at (min 20 (length - at)))

(* ---- lines ---------------------------------------------------------------------------------------------------- *)

type line = { number : int; indent : int; text : string }

let lines text =
  let one i line =
    let line = without_comment line in
    let rec indent at = if at < String.length line && line.[at] = ' ' then indent (at + 1) else at in
    let indent = indent 0 and text = String.trim line in
    if indent < String.length line && line.[indent] = '\t' && text <> "" then wrong (i + 1) "a tab, where only spaces may stand";
    if text = "" || text = "---" || text = "..." then None else Some { number = i + 1; indent; text }
  in
  List.filter_map Fun.id (List.mapi one (String.split_on_char '\n' text))

(* the name at the beginning, up to a colon with a space or nothing after it *)
let split { number; text; _ } =
  let length = String.length text in
  let rec colon at =
    if at >= length then wrong number "\"%s\" is not a name with a colon after it" text
    else if text.[at] = ':' && (at + 1 = length || is_space text.[at + 1]) then at
    else colon (at + 1)
  in
  let start = match text.[0] with ('"' | '\'') as quote -> Option.value ~default:0 (closing text quote 1) | _ -> 0 in
  let at = colon start in
  let name = String.trim (String.sub text 0 at) in
  let name = if name <> "" && (name.[0] = '"' || name.[0] = '\'') then unquoted number name else name in
  (name, String.trim (String.sub text (at + 1) (length - at - 1)))

(* Only in braces does a comma end a text without quotes. *)
let on_its_line number text =
  if String.contains "{[\"'" text.[0] then flow number text
  else if place ": " text 0 <> None then wrong number "\"%s\" needs quotes, for there is a colon in it" text
  else Scalar text

let rec block indent = function
  | line :: rest when line.indent = indent ->
    let name, after = split line in
    let value, rest =
      match (after, rest) with
      | "", next :: _ when String.starts_with ~prefix:"- " next.text || next.text = "-" ->
        (List, List.filter (fun l -> l.number > next.number && l.indent < next.indent) rest)
      | "", next :: _ when next.indent > indent -> block next.indent rest
      | "", _ -> (Nothing, rest)
      | text, _ -> (on_its_line line.number text, rest)
    in
    let more, rest = block indent rest in
    ((match more with Map fields -> Map ((name, value) :: fields) | _ -> Map [ (name, value) ]), rest)
  | line :: _ when line.indent > indent -> wrong line.number "no line above begins where it does"
  | rest -> (Map [], rest)

(* ---- the forms that there are ------------------------------------------------------------------------------------ *)

let yaml text =
  match lines text with
  | [] -> Map []
  | { text = first; number; _ } :: _ when first.[0] = '{' -> flow number (String.concat "\n" (List.map (fun l -> l.text) (lines text)))
  | first :: _ as all -> (
    match block first.indent all with v, [] -> v | _, line :: _ -> wrong line.number "no line above begins where it does")

(* as it was before MongoDB had YAML: the names of the command line *)
let is_old text =
  let is_name = String.for_all (function 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' -> true | _ -> false) in
  match lines text with
  | { text; _ } :: _ -> ( match String.index_opt text '=' with Some at -> is_name (String.trim (String.sub text 0 at)) | None -> false)
  | [] -> false

let old text =
  let one line =
    match String.index_opt line.text '=' with
    | None -> wrong line.number "\"%s\" is not name = value" line.text
    | Some i -> (
      let name = String.trim (String.sub line.text 0 i) and value = String.trim (String.sub line.text (i + 1) (String.length line.text - i - 1)) in
      match (Options.short_for name, Options.by_name name) with
      | Some _, _ when value = "false" -> None
      | Some one, _ -> Some one
      | None, Some option -> Some (option.key, Options.value option ~shown:name value)
      | None, None -> Options.wrong "Error parsing INI config file: unrecognised option '%s'" name)
  in
  List.filter_map one (lines text)

(* ---- to keys -------------------------------------------------------------------------------------------------------- *)

let free = [ "setParameter."; "systemLog.component." ]
let is_part_of_a_key key = List.exists (fun (o : Options.t) -> String.starts_with ~prefix:(key ^ ".") o.key) Options.all || List.mem (key ^ ".") free

let rec flatten key = function
  | Map fields -> List.concat_map (fun (name, v) -> flatten (if key = "" then name else key ^ "." ^ name) v) fields
  | Nothing when is_part_of_a_key key -> []
  | v when List.exists (fun prefix -> String.starts_with ~prefix key) free -> (
    match v with Scalar text -> [ (key, Bson.String text) ] | _ -> Options.wrong "Scalar option '%s' must be a single value" key)
  | v -> (
    match (Options.by_key key, v) with
    | None, _ -> Options.wrong "Unrecognized option: %s" key
    | Some option, Scalar text -> [ (option.key, Options.value option ~shown:key text) ]
    | Some _, _ -> Options.wrong "Scalar option '%s' must be a single value" key)

let rec check_twice = function
  | [] -> ()
  | (key, _) :: rest -> if List.mem_assoc key rest then Options.wrong "Error parsing YAML config: duplicate key: %s" key else check_twice rest

let parse text =
  if is_old text then old text
  else begin
    let given = flatten "" (yaml text) in
    check_twice given;
    given
  end

let%test_unit "what is wrong with a file" =
  let wrong_file text expected =
    Hunt_unit.check_raises expected (function Options.Wrong why -> Hunt_unit.contains why expected | _ -> false) (fun () -> parse text)
  in
  wrong_file "net:\n  prot: 1" "Unrecognized option: net.prot";
  wrong_file "net:\n  port: many" "Error parsing option \"net.port\" as int";
  wrong_file "net:\n  port: [1, 2]" "net.port";
  wrong_file "net: port: 1" "line 1";
  wrong_file "net:\n    port: 1\n  bindIp: localhost" "line 3";
  wrong_file "security:\n  authorization: yes please\n  authorization: enabled" "security.authorization"

let read file =
  match In_channel.with_open_bin file In_channel.input_all with
  | text -> parse text
  | exception Sys_error _ -> (
    match Unix.access file [ R_OK ] with
    | () -> Options.wrong "Error reading config file: %s" file
    | exception Unix.Unix_error (e, _, _) -> Options.wrong "Error opening config file '%s': %s" file (Unix.error_message e))
