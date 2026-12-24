(* The questions in the *.txt files here, what a real mongod said to each, and what Burrow says in memory. *)

open Burrow_core
module B = Bson

let read file = In_channel.with_open_bin (Filename.concat (if Sys.file_exists file then "" else "../conformance") file) In_channel.input_all
let documents = lazy (Ejson.of_string (read "documents.json"))
let docs name = Option.get (B.get_list (Lazy.force documents) name)

(* each question, and mongod's answer *)
let questions topic =
  let rec pairs = function
    | q :: rest when q = "" || q.[0] = '#' -> pairs rest
    | q :: a :: rest when String.starts_with ~prefix:"=> " a ->
      (Ejson.of_string q, Ejson.of_string (String.sub a 3 (String.length a - 3))) :: pairs rest
    | q :: _ -> failwith (Printf.sprintf "%s: mongod has not been asked %s yet, which record.sh does" topic q)
    | [] -> []
  in
  pairs (String.split_on_char '\n' (read (topic ^ ".txt")))

let field doc key = Option.value ~default:(B.doc []) (B.get doc key)

(* the shell that recorded the answers writes the double 5.0 as the int 5 *)
let rec plain : B.t -> B.t = function
  | Float f when Float.is_integer f && Float.abs f < 2147483648. -> Int (int_of_float f)
  | Document d -> Document (List.map (fun (k, v) -> (k, plain v)) d)
  | Array l -> Array (List.map plain l)
  | v -> v

let show v = Ejson.to_string (plain v)

(* the last digits of a sine are anyone's: what is that near to mongod's number is taken for it *)
let rec like (mongod : B.t) (v : B.t) : B.t =
  match (mongod, v) with
  | _, Float f when (match Bson.as_float mongod with Some there -> Float.abs (f -. there) <= 1e-14 *. Float.abs there | None -> false) -> mongod
  | Document there, Document here when List.compare_lengths there here = 0 -> Document (List.map2 (fun (_, there) (name, v) -> (name, like there v)) there here)
  | Array there, Array here when List.compare_lengths there here = 0 -> Array (List.map2 like there here)
  | _ -> v

(* of these it has the types of the numbers too, and every digit *)
let exact =
  [ "update"; "changes"; "events"; "output"; "stages"; "joins"; "numbers"; "arrays"; "texts"; "collations"; "transactions"; "specifications";
    "fusion"; "records"; "javascript" ]

let is_exact topic = List.mem topic exact

let said show f = match f () with v -> show v | exception Refused.Refused (code, _) -> Printf.sprintf "refused with %d" code
let expected show v = match v with B.Document [ ("error", Int code) ] -> Printf.sprintf "refused with %d" code | v -> show v

type row = { asked : string; mongod : string; burrow : string }

(* what is asked, in rows *)
let ask topic f =
  let show, like = if is_exact topic then (Ejson.to_string, fun _ v -> v) else (show, like) in
  List.map (fun (q, answer) -> { asked = show q; mongod = expected show answer; burrow = said show (fun () -> like answer (f q)) }) (questions topic)

(* a small Linux does not know time zones by name, and a browser neither these nor the properties of letters *)
let is_there f = lazy (match f () with _ -> true | exception Refused.Refused _ -> false)
let zones = is_there (fun () -> Query.Calendar.zone "Europe/Berlin")
let properties = is_there (fun () -> !Query.Pattern.properties "L")

let mentions part r =
  let n = String.length part in
  List.exists (fun i -> String.sub r.asked i n = part) (List.init (max 0 (String.length r.asked - n + 1)) Fun.id)

let answerable r = (Lazy.force zones || not (mentions "Europe/" r || mentions "America/" r)) && (Lazy.force properties || not (mentions "\\p{" r || mentions "(*UCP)" r))

(* every difference in one report, or nothing *)
let differences rows =
  match List.filter (fun r -> r.mongod <> r.burrow && answerable r) rows with
  | [] -> None
  | wrong ->
    let line r = Printf.sprintf "\n    %s\n      mongod %s\n      burrow %s" r.asked r.mongod r.burrow in
    Some (Printf.sprintf "%d of %d differ%s" (List.length wrong) (List.length rows) (String.concat "" (List.map line wrong)))

(* ---- what a question asks for, of any collection --------------------------------------------- *)

type 'c kind = {
  find : 'c -> Backend.query -> B.t list;
  insert : 'c -> B.t -> unit;
  update : 'c -> upsert:bool -> ?filters:B.t list -> B.t -> B.t -> int * int;  (** how many matched and how many changed *)
  aggregate : 'c -> B.t list -> B.t list;
  distinct : 'c -> string -> B.t -> B.t list;
  index : 'c -> Query.Key.spec -> unit;
  clear : 'c -> unit;
}

let by_id = B.doc [ ("_id", B.int 1) ]
let ids docs = B.array (List.map (fun d -> field d "_id") docs)

let find kind c q =
  let selector = field q "q" and fields = B.get q "fields" in
  let near = Query.(Matcher.near (Matcher.compile selector)) <> None in
  let sort = match B.get q "sort" with None when not near -> Some by_id | sort -> sort in
  let found = kind.find c (Backend.query ~selector ?sort ?skip:(B.get_int q "skip") ?limit:(B.get_int q "limit") ?fields ()) in
  if fields = None then ids found else B.array found

let distinct kind c q = B.array (kind.distinct c (Option.get (B.get_string q "key")) (field q "q"))

(* the documents come with the question *)
let matching kind c q =
  kind.clear c;
  List.iteri (fun i d -> kind.insert c (B.Document (("_id", B.int i) :: B.fields d))) (Option.get (B.get_list q "docs"));
  (if B.get q "key" = None then find else distinct) kind c q

(* whether each index can be made, and each document goes in then *)
let indexes kind ~fresh q =
  let c = fresh () in
  let list name = Option.value ~default:[] (B.get_list q name) in
  let said f x : B.t = match f x with () -> Bool true | exception Refused.Refused (code, _) -> Int code in
  let made = List.map (said (fun d -> kind.index c (Query.Key.of_description d))) (list "indexes") in
  let docs = List.mapi (fun i d -> said (kind.insert c) (B.Document (("_id", B.int i) :: B.fields d))) (list "docs") in
  B.doc [ ("indexes", B.array made); ("docs", B.array docs) ]

let stages = function B.Array l -> l | _ -> failwith "a pipeline is an array"
let aggregate kind c q = B.array (kind.aggregate c (stages q))
let aggregate_of kind collection q = aggregate kind (collection (Option.get (B.get_string q "from"))) (field q "ask")

let update kind c q =
  kind.clear c;
  Option.iter (fun d -> kind.insert c (B.Document (("_id", B.int 1) :: B.fields d))) (B.get q "d");
  let matched, modified = kind.update c ~upsert:(B.get_bool q "upsert" = Some true) ?filters:(B.get_list q "filters") (field q "q") (field q "u") in
  B.doc [ ("docs", B.array (kind.find c (Backend.query ()))); ("n", B.int matched); ("nModified", B.int modified) ]

let output kind ~from ~target q =
  kind.clear target;
  List.iter (kind.insert target) (docs "target");
  ignore (kind.aggregate from (stages q));
  B.array (kind.find target (Backend.query ~sort:by_id ()))

(* What an update makes of a document, and what is said of that. A replica is told no more, and has to have the same one then. *)
let update_of ?filters selector u before =
  let change = Query.Modifier.compile ?filters u in
  let position = Query.Matcher.position (Query.Matcher.compile selector) before in
  let after = Query.Modifier.apply ?position change before in
  let delta = Query.Modifier.delta ?position change ~before ~after in
  Option.iter (fun delta -> if not (B.same (Query.Delta.apply delta before) after) then failwith "a replica has another document then") delta;
  (after, delta)

(* what a change stream says of an update *)
let changes q =
  let before = B.Document (("_id", B.int 1) :: B.fields (field q "d")) in
  match update_of ?filters:(B.get_list q "filters") (field q "q") (field q "u") before with
  | after, _ when after == before -> B.Null
  | _, Some delta -> Query.Delta.describe ~expanded:true delta
  | _, None -> B.str "replace"

let expressions topic () =
  let one = List.hd (docs "one") in
  let value e = Query.Projection.(apply (project (B.doc [ ("_id", B.int 0); ("v", e); ("t", B.doc [ ("$type", e) ]) ]))) one in
  ask topic value

(* ---- in memory ----------------------------------------------------------------------------------- *)

let filled ?(indexes = []) ?(places = []) name =
  let c = Minimongo.create () in
  List.iter (fun d -> ignore (Minimongo.insert c d)) (docs name);
  let index of_ f = Minimongo.ensure_index c ~name:f ~keys:(B.doc [ (f, of_) ]) ~unique:false ~sparse:false in
  List.iter (index (B.int 1)) indexes;
  List.iter (fun (f, kind) -> index (B.str kind) f) places;
  c

(* every collection by its name, and one without documents for a name that is not there *)
let all ?(indexes = []) () =
  let known = Hashtbl.create 16 in
  let make name = if B.get (Lazy.force documents) name = None then Minimongo.create () else filled name ~indexes:(Option.value ~default:[] (List.assoc_opt name indexes)) in
  fun name -> match Hashtbl.find_opt known name with Some c -> c | None -> let c = make name in Hashtbl.add known name c; c

let bare = all ()

let memory_with others =
  { find = (fun c q -> Minimongo.(fetch (of_query c q)));
    insert = (fun c d -> ignore (Minimongo.insert c d));
    update =
      (fun c ~upsert ?filters q u ->
        let changed = Minimongo.modify c ~upsert ?filters (Backend.query ~selector:q ~limit:1 ()) u in
        let is_changed = function Some was, is -> ignore (update_of ?filters q u was); was != is | None, _ -> false in
        (List.length changed, List.length (List.filter is_changed changed)));
    aggregate = (fun c stages -> Minimongo.aggregate ~others c stages);
    distinct = (fun c key selector -> Minimongo.distinct c ~key ~selector ());
    index =
      (fun c s ->
        Minimongo.ensure_index c ~name:s.name ~keys:s.keys ~unique:s.unique ~sparse:s.sparse ?partial:(Option.map fst s.partial) ?expire_after:s.expire_after
          ~options:(s.options @ s.listed));
    clear = (fun c -> ignore (Minimongo.remove c (B.doc []))) }

let memory = memory_with bare

(* an index must not change an answer *)
let both name indexes topic f () =
  let bare = filled name and indexed = filled name ~indexes in
  ask topic (f memory bare) @ if indexes = [] then [] else ask topic (f memory indexed)

let found name indexes topic = both name indexes topic find

(* The fields by which joins look for others. *)
let looked_for =
  [ ("docs", [ "age"; "n"; "r"; "tags"; "addr.city"; "emails.address" ]); ("others", [ "tag"; "owner"; "next" ]); ("scores", [ "g"; "v" ]); ("links", [ "k" ]);
    ("lists", [ "a.b"; "a.0.b" ]); ("values", [ "a" ]); ("pairs", [ "a" ]); ("parts", [ "v" ]) ]

let topics =
  [ ("every operator between every pair of types", found "values" [ "a" ] "values");
    ("find", found "docs" [ "age"; "name"; "tags"; "addr.city"; "emails.address"; "n" ] "find");
    ("projections", found "docs" [ "n"; "tags"; "a.b" ] "projection");
    ("sorting", found "lists" [ "a.b"; "a.c"; "n" ] "sort");
    ("distinct", both "docs" [ "age"; "tags"; "a.b" ] "distinct" distinct);
    ("what an index refuses", fun () -> ask "indexes" (indexes memory ~fresh:Minimongo.create));
    ("places", found "places" [] "geo");
    ("from near to far",
     fun () ->
       let c = filled "places" ~places:[ ("at", "2dsphere"); ("p", "2d") ] in
       let memory = memory_with (function "places" -> c | name -> bare name) in
       (* in memory nothing needs an index, and every collection is there *)
       List.filter (fun r -> not (List.mem r.mongod [ "refused with 291"; "refused with 26" ])) (ask "nearby" (aggregate memory c)));
    ("matching", fun () -> ask "matching" (matching memory (filled "values")) @ ask "matching" (matching memory (filled "values" ~indexes:[ "a" ])));
    ("update", fun () -> ask "update" (update memory (Minimongo.create ())));
    ("change streams", fun () -> ask "changes" changes);
    ("aggregate", fun () -> ask "aggregate" (aggregate memory (bare "docs")));
    ("stages", fun () -> ask "stages" (aggregate_of memory bare));
    ("joins", fun () -> List.concat_map (fun all -> ask "joins" (aggregate_of (memory_with all) all)) [ bare; all ~indexes:looked_for () ]);
    ("$out and $merge",
     fun () ->
       let target = Minimongo.create () in
       Minimongo.ensure_index target ~name:"k" ~keys:(B.doc [ ("k", B.int 1) ]) ~unique:true ~sparse:true;
       ask "output" (output (memory_with (function "target" -> target | name -> bare name)) ~from:(bare "docs") ~target));
    ("expressions", expressions "expr");
    ("numbers", expressions "numbers");
    ("arrays", expressions "arrays");
    ("strings", expressions "strings");
    ("dates", expressions "dates") ]
