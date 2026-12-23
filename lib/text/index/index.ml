(* Each document is joined with others a few times only, so that this much keeps up with those that come. *)
let work written = 65_536 + (8 * written)

let add table shelf draft =
  let shelf, written = Shelf.add table shelf draft ~without:(Fun.const false) in
  if written > 0 then Shelf.settle table shelf ~work:(work written) else shelf

(* What is known of the words of one part is in memory until it is written. *)
let together = 4 * 1024 * 1024

let in_parts documents =
  let put (document : Draft.document) (parts, size) =
    match parts with
    | part :: others when size + document.size <= together -> ((document :: part) :: others, size + document.size)
    | _ -> ([ document ] :: parts, document.size)
  in
  fst (List.fold_right put documents ([], 0))

let write fields table ~gone ~come =
  let shelf = List.fold_left (Shelf.remove table) (Shelf.read table) gone in
  let shelf = if gone = [] then shelf else Shelf.settle table shelf ~work:(work 0) in
  Shelf.save table (List.fold_left (fun shelf documents -> add table shelf (Draft.make fields documents)) shelf (in_parts come))

let gather fields ~pause documents =
  let draft = Draft.make ~pause fields documents in
  fun table ~without -> Shelf.save table (fst (Shelf.add table (Shelf.read table) draft ~without))

let number = Documents.number
let at_a_time = 2 * 1024 * 1024

let tidy table ~all =
  match Shelf.tidy table (Shelf.read table) ~all ~work:at_a_time with
  | None -> true
  | Some shelf ->
      Shelf.save table shelf;
      false
