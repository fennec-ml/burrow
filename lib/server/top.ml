type sum = { mutable time : int; mutable count : int }
type sums = (string * sum) list
type t = (string, sums) Hashtbl.t

let make () = Hashtbl.create 64
let kinds = [ "total"; "readLock"; "writeLock"; "queries"; "getmore"; "insert"; "update"; "remove"; "commands" ]

let kind_of = function
  | "find" -> "queries"
  | "getMore" -> "getmore"
  | "insert" -> "insert"
  | "update" -> "update"
  | "delete" -> "remove"
  | _ -> "commands"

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
  | None ->
    let sums = List.map (fun kind -> (kind, { time = 0; count = 0 })) kinds in
    Hashtbl.replace t ns sums;
    Some sums

let note t ~db cmd ~writes ~seconds =
  let name = match cmd with Bson.Document ((name, _) :: _) -> name | _ -> "" in
  let ns = match collection_of cmd with Some collection -> db ^ "." ^ collection | None -> db and time = int_of_float (seconds *. 1_000_000.) in
  let add sums kind =
    let sum = List.assoc kind sums in
    sum.time <- sum.time + time;
    sum.count <- sum.count + 1
  in
  Option.iter (fun sums -> List.iter (add sums) [ "total"; (if writes then "writeLock" else "readLock"); kind_of name ]) (sums t ns)

let bson t =
  let one (kind, sum) = (kind, Bson.doc [ ("time", Int sum.time); ("count", Int sum.count) ]) in
  let all = Hashtbl.fold (fun ns sums all -> (ns, Bson.Document (List.map one sums)) :: all) t [] in
  Bson.Document (("note", Bson.str "all times in microseconds") :: List.sort (fun (a, _) (b, _) -> String.compare a b) all)
