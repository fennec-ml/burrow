open Query

type t = nativeint

external begin_ : Path.t array -> t = "burrow_common_begin"
external part : t -> int array -> Source.t = "burrow_common_part"
external put : t -> bool -> Raw.t list -> Raw.t list = "burrow_common_put"
external close : t -> unit = "burrow_common_close" [@@noalloc]

let for_ (calculations : Calculation.t list) =
  let numbers = Hashtbl.create 32 and all = ref [] in
  let number path =
    match Hashtbl.find_opt numbers path with
    | Some n -> n
    | None -> let n = Hashtbl.length numbers in Hashtbl.add numbers path n; all := path :: !all; n
  in
  let asked = List.map (fun (c : Calculation.t) -> Array.map number c.fields) calculations in
  let t = begin_ (Array.of_list (List.rev !all)) in
  match List.map (part t) asked with sources -> (t, sources) | exception e -> close t; raise e

let rec give ?(passing = false) t raws take =
  let others = put t passing raws in
  take ();
  if not (List.is_empty others) then give ~passing t others take
