type source = Query of Burrow.Engine.cursor | Results of { mutable rest : Bson.t list } | Changes of Changes.t
type cursor = { id : int64; ns : string; user : string option; source : source; mutable used : float; mutable busy : bool }
type t = (int64, cursor) Hashtbl.t

let create () : t = Hashtbl.create 16
let idle = 600.

let forget_idle (t : t) =
  let now = Unix.gettimeofday () in
  Hashtbl.filter_map_inplace (fun _ c -> if (not c.busy) && now -. c.used > idle then None else Some c) t

let rec new_id t =
  let id = Int64.logand (String.get_int64_le (Mirage_crypto_rng.generate 8) 0) Int64.max_int in
  if id = 0L || Hashtbl.mem t id then new_id t else id

let add t ~ns ~user source =
  forget_idle t;
  let id = new_id t in
  Hashtbl.replace t id { id; ns; user; source; used = Unix.gettimeofday (); busy = false };
  id

let find t ~user id = match Hashtbl.find_opt t id with Some c when c.user = user -> Some c | _ -> None
let remove (t : t) c =
  (match c.source with Changes s -> Changes.close s | _ -> ());
  Hashtbl.remove t c.id

let using t ~user id f =
  match find t ~user id with
  | None -> Query.Refused.refuse 43 "cursor id %Ld not found" id
  | Some { busy = true; _ } -> Query.Refused.refuse 12051 "cursor id %Ld is already in use" id
  | Some c ->
    c.busy <- true;
    Fun.protect (fun () -> f c) ~finally:(fun () -> c.busy <- false; c.used <- Unix.gettimeofday ())
