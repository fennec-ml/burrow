open Query

type t = nativeint

type way = {
  table : Burrow_lmdb.dbi;
  begins : Scan.range list;
  values : Scan.value list;
  frame : Cell.frame;
  points : bool;
  once : bool;
  whole : int;
  behind : (float * string) option;
}

external make : Burrow_lmdb.txn -> records:Burrow_lmdb.dbi -> way -> Geo.centre -> at_once:int -> t = "burrow_near_open"
external begin_ : t -> unit = "burrow_near_begin"
external close : t -> unit = "burrow_near_close" [@@noalloc]
external at_end : t -> bool = "burrow_near_at_end" [@@noalloc]
external keys : t -> int = "burrow_near_keys" [@@noalloc]
external documents : t -> int = "burrow_near_documents" [@@noalloc]
external go : t -> Path.t -> Selector.test -> certain:bool -> most:int -> unit = "burrow_near_go"
external found : t -> Raw.t list = "burrow_near_found"
external doubts : t -> Raw.t list = "burrow_near_doubts"
external settle : t -> Raw.t -> float -> unit = "burrow_near_settle"
external measured : t -> Path.t -> Raw.t -> float option = "burrow_near_measured"

let open_ txn ~records way centre ~at_once =
  let t = make txn ~records way centre ~at_once in
  match begin_ t with () -> t | exception e -> close t; raise e

let far t ~path ~distance raw = match measured t path raw with Some far -> far | None -> distance raw

let next t ~path ~certain ~others ~most ~measure =
  go t path others ~certain ~most;
  List.iter (fun raw -> Option.iter (fun ours -> settle t raw (far t ~path ~distance:(fun _ -> ours) raw)) (measure raw)) (doubts t);
  found t
