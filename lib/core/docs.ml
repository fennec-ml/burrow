let width = 5
let size = 1 lsl width

(* a place without a document has [Null] *)
type tree = Nothing | Docs of Bson.t array | Trees of tree array

(* the number of a place in the topmost array begins behind this many [bits] *)
type t = { tree : tree; bits : int; next : int }

let empty = { tree = Nothing; bits = 0; next = 0 }
let next t = t.next
let within bits at = (at lsr bits) land (size - 1)
let set a i v = let a = Array.copy a in Array.unsafe_set a i v; a

let rec find_in tree bits at =
  match tree with
  | Docs docs -> Array.unsafe_get docs (within 0 at)
  | Trees trees -> find_in (Array.unsafe_get trees (within bits at)) (bits - width) at
  | Nothing -> Bson.Null

let find t at = find_in t.tree t.bits at

(* the same in a tree that reaches further *)
let higher t = { t with tree = (if t.tree == Nothing then Nothing else Trees (set (Array.make size Nothing) 0 t.tree)); bits = t.bits + width }

let replace at doc t =
  let rec put bits = function
    | Docs docs -> Docs (set docs (within 0 at) doc)
    | Trees trees -> let i = within bits at in Trees (set trees i (put (bits - width) trees.(i)))
    | Nothing -> put bits (if bits = 0 then Docs (Array.make size Bson.Null) else Trees (Array.make size Nothing))
  in
  { t with tree = put t.bits t.tree }

let rec add doc t = if t.next lsr t.bits >= size then add doc (higher t) else { (replace t.next doc t) with next = t.next + 1 }

let remove at t =
  let rec without bits = function
    | Nothing -> Nothing
    | Docs docs -> let docs = set docs (within 0 at) Bson.Null in if Array.for_all (( == ) Bson.Null) docs then Nothing else Docs docs
    | Trees trees ->
      let i = within bits at in
      let trees = set trees i (without (bits - width) trees.(i)) in
      if Array.for_all (( == ) Nothing) trees then Nothing else Trees trees
  in
  { t with tree = without t.bits t.tree }

let to_seq ?(backwards = false) keep t =
  let nth i = if backwards then size - 1 - i else i in
  (* those of a tree that begins at the place [from], and then the [next] *)
  let rec walk bits from tree next () =
    match tree with
    | Nothing -> next ()
    | Docs docs ->
      let rec go i () =
        if i = size then next ()
        else match docs.(nth i) with Bson.Document _ as doc when keep doc -> Seq.Cons ((from + nth i, doc), go (i + 1)) | _ -> go (i + 1) ()
      in
      go 0 ()
    | Trees trees ->
      let rec go i () = if i = size then next () else walk (bits - width) (from + (nth i lsl bits)) trees.(nth i) (go (i + 1)) () in
      go 0 ()
  in
  walk t.bits 0 t.tree Seq.empty

let rec changes a b =
  if a.bits < b.bits then changes (higher a) b
  else if a.bits > b.bits then changes a (higher b)
  else
    let doc i = function Docs docs -> docs.(i) | _ -> Bson.Null and below i = function Trees trees -> trees.(i) | _ -> Nothing in
    let rec go bits from a b found =
      if a == b then found
      else
        let at i found =
          if bits > 0 then go (bits - width) (from + (i lsl bits)) (below i a) (below i b) found
          else match (doc i a, doc i b) with a, b when a == b -> found | change -> (from + i, change) :: found
        in
        List.fold_right at (List.init size Fun.id) found
    in
    go a.bits 0 a.tree b.tree []
