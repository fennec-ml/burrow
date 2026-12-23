(* Where a language has letters of its own, two of them can be one letter together *)
let scripts locale =
  match String.sub locale 0 (Option.value ~default:(String.length locale) (Seq.find (fun i -> i = String.length locale || not (locale.[i] >= 'a' && locale.[i] <= 'z')) (Seq.ints 0))) with
  | "am" -> [ (0x1200, 0x139f) ]
  | "ar" | "fa" | "ps" | "ug" | "ur" -> [ (0x600, 0x6ff) ]
  | "as" | "bn" -> [ (0x980, 0x9ff) ]
  | "be" | "bg" | "bs" | "hr" | "kk" | "ky" | "mk" | "mn" | "ru" | "sr" | "uk" -> [ (0x400, 0x52f); (0x1800, 0x18af) ]
  | "bo" | "dz" -> [ (0xf00, 0xfff) ]
  | "chr" -> [ (0x13a0, 0x13ff) ]
  | "el" -> [ (0x370, 0x3ff) ]
  | "gu" -> [ (0xa80, 0xaff) ]
  | "he" | "yi" -> [ (0x590, 0x5ff) ]
  | "hi" | "kok" | "mr" | "ne" -> [ (0x900, 0x97f) ]
  | "hy" -> [ (0x530, 0x58f) ]
  | "ja" -> [ (0x3000, 0x30ff); (0x31f0, 0x31ff); (0xff61, 0xff9f) ]
  | "ka" -> [ (0x10a0, 0x10ff) ]
  | "km" -> [ (0x1780, 0x17ff) ]
  | "kn" -> [ (0xc80, 0xcff) ]
  | "ko" -> [ (0x1100, 0x11ff); (0x3130, 0x318f) ]
  | "lo" -> [ (0xe80, 0xeff) ]
  | "ml" -> [ (0xd00, 0xd7f) ]
  | "my" -> [ (0x1000, 0x109f) ]
  | "or" -> [ (0xb00, 0xb7f) ]
  | "pa" -> [ (0xa00, 0xa7f) ]
  | "si" -> [ (0xd80, 0xdff) ]
  | "ta" -> [ (0xb80, 0xbff) ]
  | "te" -> [ (0xc00, 0xc7f) ]
  | "th" -> [ (0xe00, 0xe7f) ]
  | "zh" -> [ (0x3100, 0x312f); (0x31a0, 0x31bf) ]
  | _ -> []

let ideographs = List.filter Ideographs.among (List.init 0x30000 Fun.id)
let has_own_ideographs locale = List.mem (String.sub locale 0 2) [ "ja"; "ko"; "zh" ]

(* the one element of a character that has no other *)
let single order c =
  match Order.find order c with
  | e when e = Order.unknown -> Some (Order.implicit c)
  | e when Order.composed e || Order.count e <> 1 -> None
  | e -> ( match Elements.primary (Order.elements order) (Order.at e) with 0 -> None | p -> Some p)

(* U+FDD1 and the first letter of a script have a weight before all letters of that script, for the index of a book. That of Hangul is not
   among them, for it has it with a syllable, which is composed. *)
let beginnings base =
  let weight = function
    | [ 0xfdd1; c ] -> Some (Elements.primary (Order.elements base) (Order.at (Order.ending base (Order.step base 0xfdd1 c))))
    | _ -> None
  in
  List.sort compare (0x78040200 :: List.filter_map weight (Order.longer base))

(* Whole scripts can have another place. That changes the first byte of their weights and nothing else. *)
let moves base characters keys =
  let step (c, key) =
    let level = List.hd (String.split_on_char '\001' key) in
    match single base c with
    | Some was when String.length level <= 4 && level <> "" ->
      let is = Reading.padded level in
      if is land 0xffffff = was land 0xffffff then Some (was, (is lsr 24) - (was lsr 24)) else None
    | _ -> None
  in
  let is_ideograph p = p >= 0xfb000000 && p < 0xfe000000 in
  let add runs (p, by) =
    match runs with
    | (from, by', n) :: rest when by = by' && is_ideograph from = is_ideograph p -> (from, by, n + 1) :: rest
    | _ -> (p, by, 1) :: runs
  in
  let runs = List.rev (List.fold_left add [] (List.sort compare (List.filter_map step (List.combine characters keys)))) in
  let beginnings = beginnings base in
  let beginning letter = List.fold_left (fun last weight -> if weight <= letter then weight else last) letter beginnings in
  let rec apart before = function
    (* a letter that a language moves by itself can look like that; a script has more *)
    | (_, _, n) :: rest when n < 10 -> apart before rest
    | (_, by, _) :: rest when by = before -> apart before rest
    (* there is nothing between the last letter and the ideographs but those that a language sorts by itself *)
    | (from, by, _) :: rest -> ((if is_ideograph from then 0x7d000000 else beginning from), by) :: apart by rest
    (* what Unicode has not assigned stays where it is *)
    | [] -> if before = 0 then [] else [ (0xfe000000, 0) ]
  in
  apart 0 runs

let is_composed order c = match Order.find order c with e -> e <> Order.unknown && Order.composed e

(* grave, acute, circumflex, tilde, macron, breve, dots, ring, caron, horn, and what stands below *)
let usual_marks = [ 0x300; 0x301; 0x302; 0x303; 0x304; 0x306; 0x307; 0x308; 0x30a; 0x30b; 0x30c; 0x31b; 0x323; 0x326; 0x327; 0x328 ]

let learn server base locale =
  let known_to_all = Order.characters base in
  let own_ideographs = has_own_ideographs locale in
  let characters = known_to_all @ [ 0x378; 0xe000; 0x10ffff ] @ if own_ideographs then ideographs else List.filteri (fun i _ -> i mod 997 = 0) ideographs in
  let keys = Server.sort_keys server locale (List.map (fun c -> [ c ]) characters) in
  let moves = moves base characters keys in
  let t = Learning.start server locale (Order.derive base ~moves) in
  List.iter (fun c -> Option.iter (Learning.known t) (single base c)) (ideographs @ known_to_all);
  let ours = Learning.key t in
  let differs c key = ours (List.hd (Server.texts_of [ [ c ] ])) <> key in
  let own = List.filter_map (fun (c, key) -> if differs c key then Some c else None) (List.combine characters keys) in
  ignore (Learning.learn t (List.map (fun c -> [ c ]) own));
  ignore (Learning.learn t (Order.longer base));
  let simple = List.filter (fun c -> not (is_composed base c)) in
  if own_ideographs then ignore (Learning.learn t (List.map (fun c -> [ 0xfdd0; c ]) (simple known_to_all)));
  let in_script c = List.exists (fun (from, until) -> c >= from && c <= until) (scripts locale) in
  let letters = List.filter (fun c -> c < 0x250 || in_script c || Order.class_of base c > 0 || List.mem c [ 0x2bb; 0x2bc; 0x2010; 0x2019 ]) known_to_all in
  Learning.learn_longer t (List.sort_uniq compare (simple (letters @ List.filter (fun c -> not (Ideographs.among c || c >= 0xac00)) own)));
  (* some names are not read as each of their ideographs is by itself *)
  Learning.learn_longer ~names:true t (List.filter (fun c -> c >= 0x4e00 && c < 0xa000) own);
  (* A letter with two marks can have a place of its own, though it is no character: there are such ones in Pinyin. *)
  let marks = List.sort_uniq compare (usual_marks @ List.filter (fun c -> Order.class_of base c > 0) (List.concat_map fst (Learning.said t))) in
  let marked c = let parts = Learning.apart t (List.hd (Server.texts_of [ [ c ] ])) in List.map (fun mark -> parts @ [ mark ]) marks in
  ignore (Learning.learn t (List.concat_map marked (List.filter (fun c -> c < 0x2000 && is_composed base c) known_to_all)));
  Learning.finish t;
  t
