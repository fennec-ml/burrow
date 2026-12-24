type t = { key : int; key_size : int; at : int; size : int; sure : bool }

external find : Burrow_lmdb.txn -> Burrow_lmdb.dbi -> string -> t option = "burrow_raw_find"
external copy : int -> int -> string = "burrow_raw_copy"

let document t = copy t.at t.size
let key t = copy t.key t.key_size

external held : unit -> int = "burrow_raw_held" [@@noalloc]
external seed : int -> unit = "burrow_raw_seed" [@@noalloc]
external decode_bytes : string array -> int -> int -> int -> Query.Path.tree -> Bson.t = "burrow_raw_decode"
external passes : Query.Selector.test -> t -> int = "burrow_raw_passes" [@@noalloc]

(* the names of fields that came by last, so that each is made once; the length has to be a power of two *)
let names = Array.make 2048 ""
let () = seed (Random.State.bits (Random.State.make_self_init ()))

(* C answers with null, which no document is, if it does not know better than Codec. *)
let read tree codec t = match decode_bytes names t.at t.size 3 tree with Null -> codec (document t) | doc -> doc

(* C goes through the names for each field, and has a bit for each. If they are many it is faster to read everything and to ask a table. *)
let decode ?only =
  match Option.map (fun paths -> (Query.Path.tree paths, Query.Path.tops paths)) only with
  | None -> read All Codec.decode
  | Some (((Nothing | Part _) as tree), tops) -> read tree (Codec.decode_fields tops)
  | Some (All, tops) ->
    let wanted = Hashtbl.create 256 in
    List.iter (fun name -> Hashtbl.replace wanted name ()) tops;
    fun t -> Bson.Document (List.filter (fun (name, _) -> Hashtbl.mem wanted name) (Bson.fields (read All Codec.decode t)))

(* Codec knows documents only *)
let as_field kind bytes =
  let n = String.length bytes + 7 in
  let b = Buffer.create n in
  Buffer.add_int32_le b (Int32.of_int n);
  Buffer.add_uint8 b kind;
  Buffer.add_char b '\000';
  Buffer.add_string b bytes;
  Buffer.add_char b '\000';
  Buffer.contents b

(* ---- what C is asked --------------------------------------------------------------------------- *)

(* How many calls inside of one another a test can take: for each name of a path, for each level of what it is made of. *)
let rec calls : Query.Selector.test -> int = function
  | At { path; condition; _ } -> along (Some path) + within condition
  | All l | Any l | Not_all l | None_of l -> 1 + most calls l
  | Value { condition; _ } -> 1 + within condition
  | Whole _ | Asks _ | Runs _ -> 1

and along = function Some (path : Query.Path.t) -> 1 + along path.rest | None -> 0
and most : 'a. ('a -> int) -> 'a list -> int = fun calls l -> List.fold_left (fun n x -> max n (calls x)) 0 l

and within : Query.Selector.condition -> int = function
  | Eq v | Lt v | Lte v | Gt v | Gte v | Beyond { bound = v; _ } -> 1 + levels v
  | In (values, _) -> 1 + Array.fold_left (fun n v -> max n (levels v)) 0 values
  | Not l | Element { inner = Itself l; _ } -> 1 + most within l
  | Element { inner = Within test; _ } -> 1 + calls test
  | Collated { keys; _ } -> 1 + within keys
  | Regex _ | Exists | Type _ | Size _ | Mod _ | Bits _ | Place _ | Near _ | Never -> 1

and levels : Bson.t -> int = function Document fields -> 1 + most (fun (_, v) -> levels v) fields | Array l -> 1 + most levels l | _ -> 0

(* Each takes up to 350 bytes of the stack, and that of a thread can have 128 KB. *)
let is_shallow : Query.Selector.inner -> bool = function Itself l -> most within l <= 100 | Within test -> calls test <= 100

let test matcher =
  let test = Query.Matcher.test matcher in
  if is_shallow (Within test) then test else Whole (Query.Matcher.matches matcher)

(* as C counts them *)
let ask test raw = match passes test raw with 0 -> Some false | 1 -> Some true | _ -> None

let rec has_script : Query.Selector.test -> bool = function
  | Runs _ -> true
  | All l | Any l | Not_all l | None_of l -> List.exists has_script l
  | At _ | Value _ | Whole _ | Asks _ -> false

let scripted matcher =
  let rec told : Query.Selector.test -> t -> bool = function
    | Runs script -> fun raw -> script.holds_at ~at:raw.at ~size:raw.size
    | All l -> all l
    | Any l -> any l
    | Not_all l -> let all = all l in fun raw -> not (all raw)
    | None_of l -> let any = any l in fun raw -> not (any raw)
    | test ->
      let asked : Query.Selector.test = if is_shallow (Within test) then test else Whole (Query.Matcher.passes test) in
      fun raw -> ( match ask asked raw with Some holds -> holds | None -> Query.Matcher.passes test (read All Codec.decode raw))
  and all l = let l = List.map told l in fun raw -> List.for_all (fun holds -> holds raw) l
  and any l = let l = List.map told l in fun raw -> List.exists (fun holds -> holds raw) l in
  let test = Query.Matcher.test matcher in
  if has_script test then Some (told test) else None

let value ~at ~size ~kind =
  match decode_bytes names at size kind All with
  | Null when kind <> 0 -> ( match Codec.decode (as_field kind (copy at size)) with Document [ (_, v) ] -> v | _ -> Null)
  | v -> v
