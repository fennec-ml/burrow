(* JavaScript has tables. OCaml's own bring the generator of random numbers along, for their seed. Keys are strings here, and
   with [Make] whatever has a hash. *)

external hash : 'a -> int = "burrow_hash"

type ('k, 'v) t = ('k, 'v) Table.t

let create (_ : int) : (string, 'v) t = Table.create ()
let find_opt (t : (string, 'v) t) key = Table.find_opt t key
let find t key = match find_opt t key with Some v -> v | None -> raise Not_found
let mem (t : (string, 'v) t) key = Table.mem t key
let replace (t : (string, 'v) t) key v = Table.replace t key v
let add = replace (* one for each key is all that is asked of it here *)
let remove (t : (string, 'v) t) key = Table.remove t key
let iter f (t : (string, 'v) t) = List.iter (fun (key, v) -> f key v) (Table.bindings t)
let fold f (t : (string, 'v) t) acc = List.fold_left (fun acc (key, v) -> f key v acc) acc (Table.bindings t)
let reset (t : (string, 'v) t) = Table.clear t

module type HashedType = sig
  type t

  val equal : t -> t -> bool
  val hash : t -> int
end

module type S = sig
  type key
  type 'v t

  val create : int -> 'v t
  val find : 'v t -> key -> 'v
  val find_opt : 'v t -> key -> 'v option
  val mem : 'v t -> key -> bool
  val add : 'v t -> key -> 'v -> unit
  val replace : 'v t -> key -> 'v -> unit
  val remove : 'v t -> key -> unit
  val length : 'v t -> int
  val iter : (key -> 'v -> unit) -> 'v t -> unit
  val fold : (key -> 'v -> 'acc -> 'acc) -> 'v t -> 'acc -> 'acc
  val to_seq : 'v t -> (key * 'v) Seq.t
end

module Make (Key : HashedType) : S with type key = Key.t = struct
  type key = Key.t
  type 'v t = (int, (Key.t * 'v) list) Table.t

  let create (_ : int) : 'v t = Table.create ()
  let alike (t : 'v t) key = Option.value ~default:[] (Table.find_opt t (Key.hash key))
  let find_opt t key = Option.map snd (List.find_opt (fun (k, _) -> Key.equal key k) (alike t key))
  let find t key = match find_opt t key with Some v -> v | None -> raise Not_found
  let mem t key = List.exists (fun (k, _) -> Key.equal key k) (alike t key)
  let add t key v = Table.replace t (Key.hash key) ((key, v) :: alike t key)
  let replace t key v = Table.replace t (Key.hash key) ((key, v) :: List.filter (fun (k, _) -> not (Key.equal key k)) (alike t key))
  let iter f t = List.iter (fun (_, alike) -> List.iter (fun (key, v) -> f key v) alike) (Table.bindings t)
  let length t = List.fold_left (fun n (_, alike) -> n + List.length alike) 0 (Table.bindings t)

  let remove t key =
    match List.filter (fun (k, _) -> not (Key.equal key k)) (alike t key) with
    | [] -> Table.remove t (Key.hash key)
    | others -> Table.replace t (Key.hash key) others

  let fold f t acc = List.fold_left (fun acc (_, alike) -> List.fold_left (fun acc (key, v) -> f key v acc) acc alike) acc (Table.bindings t)
  let to_seq t = Seq.concat_map (fun (_, alike) -> List.to_seq alike) (List.to_seq (Table.bindings t))
end
