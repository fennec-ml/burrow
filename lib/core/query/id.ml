let unmistakable = "23456789ABCDEFGHJKLMNPQRSTWXYZabcdefghijkmnopqrstuvwxyz"

(* Seeded from the system, one per domain. The generator of Stdlib starts every process, and every browser tab, from the same
   seed: two of them would hand out the same ids. So would a process and one that was forked from it, until that begins anew. *)
type source = { random : Random.State.t; process : string; mutable count : int; since : int }

let forks = ref (Fun.const 0)

let anew () =
  let random = Random.State.make_self_init () in
  let process = String.init 10 (fun _ -> "0123456789abcdef".[Random.State.int random 16]) in
  { random; process; count = Random.State.int random 0x1000000; since = !forks () }

let own = Domain.DLS.new_key (fun () -> ref (anew ()))
let source () = let it = Domain.DLS.get own in if !it.since <> !forks () then it := anew (); !it

let random () = Random.State.float (source ()).random 1.

let random_id ?(n = 17) ?rng () =
  let rng = match rng with Some rng -> rng | None -> Random.State.int (source ()).random in
  let len = String.length unmistakable in
  String.init n (fun _ -> unmistakable.[rng len])

let%prop "random_id has the requested length" = fun (n : int) ->
  let n = n land 63 in
  String.length (random_id ~n ()) = n

let%prop "random_id uses only unmistakable characters" = fun (n : int) ->
  let n = n land 31 in
  String.for_all
    (fun c -> String.contains "23456789ABCDEFGHJKLMNPQRSTWXYZabcdefghijkmnopqrstuvwxyz" c)
    (random_id ~n ())

(* the default stream is self-seeded and independent of the global [Random]: two processes (two
   browser tabs) starting from the same fixed global seed must still mint different ids — they used to
   replay one sequence, colliding optimistic inserts across clients *)
let%test "random_id does not replay the global Random's fixed-seed stream" =
  Random.init 7; let a = random_id () in
  Random.init 7; let b = random_id () in
  a <> b

(* the seconds, five random bytes of the process and three that count up *)
let object_id () =
  let it = source () in
  it.count <- (it.count + 1) land 0xffffff;
  let seconds = match !Calendar.now () with ms -> Int64.div ms 1000L | exception Refused.Refused _ -> Int64.of_int (Random.State.int it.random 0x3fffffff) in
  Printf.sprintf "%08Lx%s%06x" (Int64.logand seconds 0xffffffffL) it.process it.count

(* ── Id ── *)
let%test "object_id is 24 hex chars" =
  let s = object_id () in
  String.length s = 24 && String.for_all (fun c -> String.contains "0123456789abcdef" c) s

(* a name with a dollar is for a reference *)
let rec plain : Bson.t -> unit = function
  | Document (("$ref", String _) :: ("$id", _) :: ("$db", String _) :: fields | ("$ref", String _) :: ("$id", _) :: fields | fields) ->
    let field (name, v) =
      if Bson.is_operator_key name then Refused.refuse 52 "_id fields may not contain '$'-prefixed fields: %s is not valid for storage." name;
      plain v
    in
    List.iter field fields
  | Array l -> List.iter plain l
  | _ -> ()

let check : Bson.t -> unit = function
  | Array _ -> Refused.refuse 53 "The '_id' value cannot be of type array"
  | Regex _ -> Refused.refuse 53 "The '_id' value cannot be of type regex"
  | id -> plain id

(* This is asked of every new document, and few names are so short. *)
let rec has_id = function [] -> false | (name, _) :: rest -> (String.length name = 3 && String.equal name "_id") || has_id rest

let first (doc : Bson.t) : Bson.t =
  match doc with
  | Document (field :: rest) when has_id rest -> (
    match List.partition (fun (name, _) -> String.equal name "_id") (field :: rest) with
    | [ id ], others -> Document (id :: others)
    | _ -> Refused.refuse 2 "can't have multiple _id fields in one document")
  | _ -> doc

let given ~make : Bson.t -> Bson.t * Bson.t = function
  | Document fields as doc -> ( match Bson.field "_id" fields with Some id -> (id, first doc) | None -> let id = make () in (id, Document (("_id", id) :: fields)))
  | other -> raise (Refused.Refused (14, "a document has to be an object, not " ^ Bson.brief other))
