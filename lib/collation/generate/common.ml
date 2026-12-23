(* The order that all languages have in common, from nothing but what a server says of every character there can be. *)

let all = List.filter (fun c -> c < 0xd800 || c >= 0xe000) (List.init 0x110000 Fun.id)

(* ---- what a character consists of ---------------------------------------------------- *)

(* The last level of a sort key has the characters of a text themselves, taken apart and with their marks in order. They are written as
   their differences: see Sort_key, which writes what this reads. *)
let identical level =
  let at = ref 0 in
  let next () = incr at; Char.code level.[!at - 1] in
  let rec digits n value = if n = 0 then value else digits (n - 1) ((value * 253) + next () - 3) in
  (* where the long ones begin, one first byte belongs to both, and the second one says to which *)
  let difference lead =
    let second () = Char.code level.[!at] in
    if lead = 255 && second () >= 6 then digits 3 0
    else if lead > 252 || (lead = 252 && second () >= 45) then digits 2 (lead - 252)
    else if lead >= 210 then digits 1 (lead - 210)
    else if lead >= 49 then lead - 0x81
    else if lead >= 7 || (lead = 6 && second () >= 214) then digits 1 (lead - 49)
    else if lead > 3 || second () >= 253 then digits 2 (lead - 7)
    else digits 3 (-1)
  in
  let rec go last =
    if !at = String.length level then []
    else
      match next () with
      | 2 -> 0xfffe :: go 0
      | lead -> let c = difference lead + if last >= 0x4e00 && last < 0xa000 then 0x9fff - 10667 else (last land lnot 0x7f) + 80 in c :: go c
  in
  go 0

let level n key = Option.value ~default:"" (List.nth_opt (String.split_on_char '\001' key) n)
let taken_apart server texts = List.map (fun key -> identical (level 4 key)) (Server.sort_keys server "en" ~with_:[ ("strength", Bson.int 5) ] texts)

(* ---- marks ------------------------------------------------------------------------------ *)

(* The lowest class and the highest one: whatever is a mark changes places with one of them. *)
let overlay = 0x334
let below = 0x345

let marks server characters =
  let swapped texts = List.map2 ( <> ) texts (taken_apart server texts) in
  let first = swapped (List.map (fun c -> [ below; c ]) characters) and last = swapped (List.map (fun c -> [ c; overlay ]) characters) in
  List.filter_map (fun (c, is) -> if is then Some c else None) (List.combine characters (List.map2 ( || ) first last))

(* A text of all marks comes back in the order of their classes. Those of one class stay as they stood, so that the first of them is the
   last one if the text is written backwards. *)
let classes server characters =
  let marks = marks server characters in
  let up, down = match taken_apart server [ marks; List.rev marks ] with [ up; down ] -> (up, down) | _ -> assert false in
  let rec until first class_ = function c :: rest when c = first -> (c :: class_, rest) | c :: rest -> until first (c :: class_) rest | [] -> assert false in
  let rec go number up down =
    match up with
    | [] -> []
    | first :: _ ->
      let class_, down = until first [] down in
      List.map (fun c -> (c, number)) class_ @ go (number + 1) (List.filteri (fun i _ -> i >= List.length class_) up) down
  in
  go 1 up down

(* ---- the order -------------------------------------------------------------------------- *)

type t = {
  learned : Learning.t;
  composed : (int * int list) list;
  classes : (int * int) list;
  zeros : int list;
  ideographs : int list;  (* in their order *)
}

let is_syllable c = c >= 0xac00 && c < 0xd7a4

let learn server =
  let keys = Server.sort_keys server "en" (List.map (fun c -> [ c ]) all) in
  let ideographs, others = List.partition (fun (c, _) -> Ideographs.among c) (List.combine all keys) in
  let ideographs = List.map fst (List.stable_sort (fun (_, a) (_, b) -> String.compare a b) ideographs) in
  let unassigned = Learning.key (Learning.start server "en" (Order.create ~classes:[] ~zeros:[ 0x110000 ])) in
  let assigned = List.filter_map (fun (c, key) -> if unassigned (List.hd (Server.texts_of [ [ c ] ])) = key then None else Some c) others in
  let parts = List.combine assigned (taken_apart server (List.map (fun c -> [ c ]) assigned)) in
  let composed, simple = List.partition (fun (c, parts) -> parts <> [ c ]) (List.filter (fun (c, _) -> not (is_syllable c)) parts) in
  let simple = List.map fst simple in
  let classes = classes server simple in
  let zeros =
    List.filter_map (fun (c, key) -> if level 0 key = "\x0f\x02" then Some c else None)
      (List.combine simple (Server.sort_keys server "en" ~with_:[ ("numericOrdering", Bson.bool true) ] (List.map (fun c -> [ c ]) simple)))
  in
  let order = Order.create ~classes ~zeros in
  List.iter (fun (c, parts) -> Order.compose order c parts) composed;
  let learned = Learning.start server "en" order in
  List.iteri (fun rank _ -> Learning.known learned (Ideographs.primary rank)) ideographs;
  ignore (Learning.learn learned (List.map (fun c -> [ c ]) simple));
  (* some letters are composed of others, and yet letters of their own *)
  ignore (Learning.learn learned (List.map snd composed));
  (* what stands behind this one is the first character of a script in the index of a book *)
  ignore (Learning.learn learned (List.map (fun c -> [ 0xfdd1; c ]) simple));
  (* the two that are sorted as one are of one script *)
  let blocks = List.sort_uniq compare (List.map (fun c -> c / 256) simple) in
  List.iter (fun block -> Learning.learn_longer learned (List.filter (fun c -> c / 256 = block) simple)) blocks;
  Learning.finish learned;
  { learned; composed; classes; zeros; ideographs }
