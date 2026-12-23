type sum = { mutable time : int; mutable count : int }
type sums = { kinds : (string * sum) list; reads : sum; writes : sum; others : sum }
type t = (string, sums) Hashtbl.t

let make () = Hashtbl.create 64
let nothing () = { time = 0; count = 0 }

let no_sums () =
  let kinds = [ "total"; "readLock"; "writeLock"; "queries"; "getmore"; "insert"; "update"; "remove"; "commands" ] in
  { kinds = List.map (fun kind -> (kind, nothing ())) kinds; reads = nothing (); writes = nothing (); others = nothing () }

let kind_of = function
  | "find" -> "queries"
  | "getMore" -> "getmore"
  | "insert" -> "insert"
  | "update" -> "update"
  | "delete" -> "remove"
  | _ -> "commands"

let latency_of sums name = match Metrics.sort_of name with Reads -> sums.reads | Writes -> sums.writes | Others -> sums.others

let collection_of (cmd : Bson.t) =
  match cmd with
  | Document (("getMore", _) :: _) -> Fields.text cmd "collection"
  | Document ((_, String name) :: _) -> Some name
  | _ -> None

(* a client can make up names, but not fill the memory with them *)
let most = 10_000

let sums t ns =
  match Hashtbl.find_opt t ns with
  | Some sums -> Some sums
  | None when Hashtbl.length t >= most -> None
  | None -> let sums = no_sums () in Hashtbl.replace t ns sums; Some sums

let note t ~db cmd ~writes ~seconds =
  let name = match cmd with Bson.Document ((name, _) :: _) -> name | _ -> "" in
  let ns = match collection_of cmd with Some collection -> db ^ "." ^ collection | None -> db and time = int_of_float (seconds *. 1_000_000.) in
  let add sum =
    sum.time <- sum.time + time;
    sum.count <- sum.count + 1
  in
  let add_all sums =
    List.iter (fun kind -> add (List.assoc kind sums.kinds)) [ "total"; (if writes then "writeLock" else "readLock"); kind_of name ];
    add (latency_of sums name)
  in
  Option.iter add_all (sums t ns)

let bson t =
  let one (kind, sum) = (kind, Bson.doc [ ("time", Int sum.time); ("count", Int sum.count) ]) in
  let all = Hashtbl.fold (fun ns sums all -> (ns, Bson.Document (List.map one sums.kinds)) :: all) t [] in
  Bson.Document (("note", Bson.str "all times in microseconds") :: List.sort (fun (a, _) (b, _) -> String.compare a b) all)

let latencies t ns =
  let sums = Option.value ~default:(no_sums ()) (Hashtbl.find_opt t ns) and long n = Bson.Int64 (Int64.of_int n) in
  let one sum = Bson.doc [ ("latency", long sum.time); ("ops", long sum.count) ] in
  Bson.doc [ ("commands", one sums.others); ("reads", one sums.reads); ("writes", one sums.writes) ]
