open Packed

let all text f =
  let r = read text and l = ref [] in
  each r (fun () -> l := f r :: !l);
  List.rev !l

let times n f = List.init n (fun _ -> f ())

(* ranges of characters, each as far from the end of the last one as it says *)
let ranges r =
  let last = ref 0 in
  List.concat (times (number r) (fun () ->
      let first = !last + number r in
      last := first + number r;
      List.init (!last - first + 1) (fun i -> first + i)))

(* ---- what elements are made of -------------------------------------------------------- *)

(* The primary weights go up in steps, in the third byte or in the second one. No byte is 0 or 1. *)
let primaries () =
  let r = read Root_table.primaries and l = Dynarray.create () and last = ref 0 in
  let rec up by p = if (p land 255) + by <= 255 then p + by else (up 1 (p lsr 8) lsl 8) + ((p + by + 2) land 255) in
  let next p = last := p; Dynarray.add_last l (p lsl 8) in
  each r (fun () ->
      next (!last + number r);
      let more = number r in
      if more > 0 then
        let by = number r in
        for _ = 1 to more do next (if by land 1 = 1 then up (by / 2) !last else up (by / 2) (!last lsr 8) lsl 8) done);
  Dynarray.to_array l

(* the other weights, and whether there is a primary one *)
let kinds () = Array.of_list (all Root_table.kinds (fun r -> let secondary = number r in let n = number r in ((secondary lsl 16) lor (n / 2), n land 1 = 1)))

(* An element is one of the kinds. A primary weight is one that is so far from the last one in their order, or that of an ideograph. *)
let element primaries kinds last r () =
  match kinds.(number r) with
  | weights, false -> (0, weights)
  | weights, true ->
    let n = number r in
    if n land 1 = 1 then (Ideographs.primary (n / 2), weights)
    else begin
      last := if n land 2 = 0 then !last + (n / 4) else !last - (n / 4);
      (primaries.(!last), weights)
    end

(* ---- the order ------------------------------------------------------------------------- *)

(* 0 passes over characters, an even number is so many that each have the next primary weight and nothing special, an odd one is the
   number of elements of one character *)
let characters t primaries kinds =
  let r = read Root_table.characters and last = ref (-1) and c = ref 0 in
  let next elements = Order.define t [ !c ] elements; incr c in
  each r (fun () ->
      match number r with
      | 0 -> c := !c + number r
      | n when n land 1 = 1 -> next (times (n / 2) (element primaries kinds last r))
      | n -> for _ = 1 to n / 2 do incr last; next [ (primaries.(!last), Elements.common) ] done)

let exchanged t =
  let r = read Root_table.exchanged in
  each r (fun () ->
      let vowels = ranges r in
      let consonants = ranges r in
      List.iter (fun v -> List.iter (fun c -> Order.define t [ v; c ] (Order.elements_of t c @ Order.elements_of t v)) consonants) vowels)

let contractions t primaries kinds =
  let r = read Root_table.contractions in
  each r (fun () ->
      let text = times (number r) (fun () -> number r) in
      Order.define t text (times (number r) (element primaries kinds (ref 0) r)))

let decompositions t =
  let r = read Root_table.decompositions and c = ref (-1) and last = ref 0 in
  each r (fun () ->
      c := !c + 1 + number r;
      Order.compose t !c (times (number r) (fun () -> last := !last + signed r; !last)))

let classes () =
  let next = ref 0 in
  List.concat (all Root_table.classes (fun r ->
      let first = !next + number r in
      next := first + 1 + number r;
      let class_ = number r in
      List.init (!next - first) (fun i -> (first + i, class_))))

let zeros () = let last = ref 0 in all Root_table.digits (fun r -> last := !last + number r; !last)

let order =
  Once.make (fun () ->
      let t = Order.create ~classes:(classes ()) ~zeros:(zeros ()) in
      let primaries = primaries () and kinds = kinds () in
      characters t primaries kinds;
      exchanged t;
      contractions t primaries kinds;
      decompositions t;
      t)
