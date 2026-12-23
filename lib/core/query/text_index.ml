open Refused

type asked = { search : string; language : string option; case : bool; diacritics : bool }

let asked (v : Bson.t) =
  let fields = match v with Document fields -> fields | _ -> refuse 2 "$text expects an object" in
  let wrong name expected v = refuse 14 "\"%s\" had the wrong type. Expected %s, found %s" name expected (Schema.type_name v) in
  let text name = match Bson.field name fields with None -> None | Some (Bson.String s) -> Some s | Some v -> wrong name "string" v in
  let flag name = match Bson.field name fields with None -> false | Some (Bson.Bool b) -> b | Some v -> wrong name "bool" v in
  let search = match text "$search" with Some search -> search | None -> refuse 4 "Missing expected field \"$search\"" in
  let language = match text "$language" with Some "" -> None | language -> language in
  let asked = { search; language; case = flag "$caseSensitive"; diacritics = flag "$diacriticSensitive" } in
  let known = [ "$search"; "$language"; "$caseSensitive"; "$diacriticSensitive" ] in
  if List.exists (fun (name, _) -> not (List.mem name known)) fields then refuse 2 "extra fields in $text";
  asked

let rec is_asked_in (selector : Bson.t) =
  let one = function "$text", _ -> true | ("$and" | "$or"), Bson.Array l -> List.exists is_asked_in l | _ -> false in
  match selector with Document fields -> List.exists one fields | _ -> false

let not_first () = refuse 17313 "$match with $text is only allowed as the first pipeline stage"

type table = { find : string -> string option; from : string -> (string * string) Seq.t; put : string -> string -> unit; remove : string -> unit }
type memory = { table : table; edited : (table -> unit) -> memory }
type lookup = { table : table; document : string -> Bson.t option; passed : int array }
type found = { id : string; number : int; score : float }
type reading = { next : lookup -> (found * reading) option }

type search = {
  words : int;
  score : Bson.t -> float option;
  count : prefix:string -> lookup -> int;
  all : prefix:string -> scored:bool -> reading;
  best : prefix:string -> enough:int option -> reading;
  in_full : Bson.t;
  explained : unit -> Bson.t;
}

let places search = search.words + 1
let lookup search table document = { table; document; passed = Array.make (places search) 0 }

type document = { id : string; prefix : string; value : Bson.t; size : int }

(* What encodes some values is never the beginning of what encodes others, so one that is cut is like no other either. *)
let longest = 255

let prefix values =
  let all = String.concat "" (List.map Key_codec.encode values) in
  if String.length all < longest then (all, true) else (String.sub all 0 longest, false)

type inspection = { terms : document -> int option; others : unit -> int }

type t = {
  keys : Bson.t;
  ordinary : (string * Bson.t) list;
  before : int;
  options : (string * Bson.t) list;
  reads : string list option;
  size : Bson.t -> int;
  terms : Bson.t -> (string * float) list;
  same : Bson.t -> Bson.t -> bool;
  number : table -> string -> int option;
  write : table -> gone:string list -> come:document list -> unit;
  gather : pause:(unit -> unit) -> document list -> table -> without:(string -> bool) -> unit;
  tidy : table -> all:bool -> bool;
  inspect : table -> inspection;
  search : asked -> search;
  everything : unit -> search;
  memory : memory;
}

let is_one keys = List.exists (fun (_, v) -> v = Bson.String "text") keys
let library = ref None
let option_names = [ "weights"; "default_language"; "language_override"; "textIndexVersion" ]
let no_library = 67
let missing _ = refuse no_library "text indexes are a library of their own, burrow.text: call Burrow_text.install () at the beginning of the program"

(* It is known what it is, and that nobody can write into it. *)
let unusable keys options =
  let is_text (name, _) = name = "_fts" || name = "_ftsx" in
  let table = { find = missing; from = missing; put = missing; remove = missing } in
  { keys = Document keys;
    ordinary = List.filter (fun key -> not (is_text key)) keys;
    before = Option.value ~default:0 (List.find_index is_text keys);
    options;
    reads = None;
    size = missing;
    terms = missing;
    same = (fun a b -> a == b);
    number = missing;
    write = missing;
    gather = (fun ~pause:_ -> missing);
    tidy = missing;
    inspect = missing;
    search = missing;
    everything = missing;
    memory = ({ table; edited = missing } : memory) }

let make ?(stored = false) keys ~options =
  match !library with Some make -> make keys ~options | None -> if stored then unusable keys options else missing ()
