(* JavaScript has tables. OCaml's own bring the generator of random numbers along, for their seed. Keys are strings here, and
   with [Make] whatever has a hash. *)

external hash : 'a -> int = "burrow_hash"

type ('k, 'v) t = ('k, 'v) Table.t

let create (_ : int) : (string, 'v) t = Table.create ()
let find_opt (t : (string, 'v) t) key = Table.find_opt t key
let mem (t : (string, 'v) t) key = Table.mem t key
let replace (t : (string, 'v) t) key v = Table.replace t key v
let remove (t : (string, 'v) t) key = Table.remove t key
let fold f (t : (string, 'v) t) acc = List.fold_left (fun acc (key, v) -> f key v acc) acc (Table.bindings t)

module type HashedType = sig
  type t

  val equal : t -> t -> bool
  val hash : t -> int
end

module type S = sig
  type key
  type 'v t

  val create : int -> 'v t
  val find_opt : 'v t -> key -> 'v option
  val mem : 'v t -> key -> bool
  val add : 'v t -> key -> 'v -> unit
  val replace : 'v t -> key -> 'v -> unit
end

module Make (Key : HashedType) : S with type key = Key.t = struct
  type key = Key.t
  type 'v t = (int, (Key.t * 'v) list) Table.t

  let create (_ : int) : 'v t = Table.create ()
  let alike (t : 'v t) key = Option.value ~default:[] (Table.find_opt t (Key.hash key))
  let find_opt t key = Option.map snd (List.find_opt (fun (k, _) -> Key.equal key k) (alike t key))
  let mem t key = List.exists (fun (k, _) -> Key.equal key k) (alike t key)
  let add t key v = Table.replace t (Key.hash key) ((key, v) :: alike t key)
  let replace t key v = Table.replace t (Key.hash key) ((key, v) :: List.filter (fun (k, _) -> not (Key.equal key k)) (alike t key))
end
