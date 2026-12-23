(* ---- texts ---------------------------------------------------------------------- *)

(* What an editor does not show, or shows somewhere else, is written as a number. *)
let is_plain order c =
  let right_to_left = (c >= 0x590 && c < 0x900) || (c >= 0xfb1d && c < 0xfe00) || (c >= 0xfe70 && c < 0xff00) in
  let e = Order.find order c in
  Ideographs.among c || (c >= 0xac00 && c < 0xd7a4)
  || (not (right_to_left || List.mem c [ 0x20; 0x22; 0x3d; 0x5c; 0xa0 ]))
     && c < 0x20000 && Order.class_of order c = 0 && e <> Order.unknown
     && (Order.composed e || (Order.count e > 0 && Elements.primary (Order.elements order) (Order.at e) > 0))

let parts order c = let e = Order.find order c in List.init (Order.count e) (fun i -> Elements.primary (Order.elements order) (Order.at e + i))

let composed order =
  let all = Hashtbl.create 2048 in
  let add c = match Order.find order c with e when Order.composed e && Order.count e > 1 -> Hashtbl.replace all (parts order c) c | _ -> () in
  List.iter add (List.rev (Order.characters order));
  all

let show order c = if is_plain order c then List.hd (Server.texts_of [ [ c ] ]) else Printf.sprintf "\\u{%x}" c

let text order composed codes =
  let rec go before after =
    match Hashtbl.find_opt composed before with
    | Some c when is_plain order c -> show order c ^ String.concat "" (List.map (show order) after)
    | _ -> (
      match List.rev before with
      | [] | [ _ ] -> String.concat "" (List.map (show order) (before @ after))
      | last :: rest -> go (List.rev rest) (last :: after))
  in
  go codes []

(* ---- elements ------------------------------------------------------------------- *)

let rec without_zeros s =
  let n = String.length s in
  if n > 2 && String.sub s (n - 2) 2 = "00" then without_zeros (String.sub s 0 (n - 2)) else s

let element (primary, weights) =
  let short digits w = without_zeros (Printf.sprintf "%0*x" digits w) in
  let secondary = weights lsr 16 and tertiary = weights land 0xffff in
  let p = if primary = 0 then "" else short 8 primary in
  let s = if secondary = 0x0500 then "" else if secondary = 0 then "0" else short 4 secondary in
  let t = if tertiary = 0x0500 then "" else "/" ^ short 4 tertiary in
  if s = "" && t = "" then p else p ^ "/" ^ s ^ t

(* ---- ideographs ------------------------------------------------------------------ *)

(* those that have a weight of their own each, in their order, with what else has one between them: a text of several characters, which is
   among the letters, leaves its place empty *)
let sorted said =
  let primary = function _, [ (p, _) ] -> p | _ -> 0 in
  let is_usual weights = weights land 0xffff3fff = Elements.common in
  let is_ideograph = function
    | ([ c ], [ (_, w) ]) -> Ideographs.among c && is_usual w
    | ([ 0xfdd0; _ ], [ (_, w) ]) -> is_usual w
    | _ -> false
  in
  match List.sort Int.compare (List.map primary (List.filter is_ideograph said)) with
  | first :: _ as all when List.length all > 100 ->
    let last = List.fold_left Int.max first all in
    let is_among = function ([ _ ] | [ 0xfdd0; _ ]), [ (p, w) ] -> first <= p && p <= last && is_usual w | _ -> false in
    let own, letters = List.partition is_among said in
    let taken = List.map primary own in
    let is_name = function (_ :: _ :: _, (p, _) :: _) -> first < p && p < last && not (List.mem p taken) | _ -> false in
    let names = List.map (fun (_, elements) -> ([], [ List.hd elements ])) (List.filter is_name letters) in
    (Some (first lsr 24, List.map fst (List.sort (fun a b -> Int.compare (primary a) (primary b)) (own @ names))), letters)
  | _ -> (None, said)

let show_sorted order texts =
  let rec run last = function [ c ] :: rest when c = last + 1 -> run c rest | rest -> (last, rest) in
  let rec go = function
    | [ c ] :: rest ->
      let last, after = run c rest in
      if last - c >= 2 then (show order c, 2) :: ("-", 1) :: (show order last, 2) :: go after else (show order c, 2) :: go rest
    | [] :: rest -> ("_", 1) :: go rest
    | text :: rest -> (String.concat "" (List.map (show order) text), 8) :: go rest
    | [] -> []
  in
  go texts

(* those that are read like a Korean syllable and have its elements but for the accent of the last one *)
let by_reading order said =
  let without_accent elements = match List.rev elements with (p, w) :: rest -> List.rev ((p, (0x0500 lsl 16) lor (w land 0xffff)) :: rest) | [] -> [] in
  let syllables = Hashtbl.create 11_172 in
  List.iter
    (fun c -> let cs, n = Text.characters order (List.hd (Server.texts_of [ [ c ] ])) in
      Hashtbl.replace syllables (List.concat_map (Order.elements_of order) (Array.to_list (Array.sub cs 0 n))) c)
    (List.init 11_172 (fun i -> 0xac00 + i));
  let reading = function ([ c ], elements) when Ideographs.among c -> Hashtbl.find_opt syllables (without_accent elements) | _ -> None in
  let own, letters = List.partition (fun x -> reading x <> None) said in
  let own = List.sort compare (List.map (fun ((text, elements) as x) -> (Option.get (reading x), elements, List.hd text)) own) in
  let rec go last = function
    | (syllable, _, c) :: rest -> (if syllable = last then [] else [ (show order syllable, 2) ]) @ ((show order c, 2) :: go syllable rest)
    | [] -> []
  in
  (go 0 own, letters)

(* ---- the source ------------------------------------------------------------------ *)

(* a literal of many lines from words that are so wide *)
let literal words =
  let b = Buffer.create 1024 and line = ref 0 in
  Buffer.add_char b '"';
  List.iter
    (fun (word, width) ->
      if !line + width > 150 then begin Buffer.add_string b "\\\n     "; line := 0 end;
      Buffer.add_string b word;
      line := !line + width)
    words;
  Buffer.add_char b '"';
  Buffer.contents b

let usual settings =
  let differs = function
    | "caseFirst", Bson.String "upper" -> Some "case_first = Upper"
    | "alternate", String "shifted" -> Some "alternate = Shifted"
    | "normalization", Bool true -> Some "normalization = true"
    | "backwards", Bool true -> Some "backwards = true"
    | _ -> None
  in
  match List.filter_map differs settings with [] -> "" | l -> Printf.sprintf " ~usual:{ root with %s }" (String.concat "; " l)

let like = function Some name -> Printf.sprintf " ~like:%S" name | None -> ""

let language base ~name ~settings ~like:other (t : Learning.t) =
  let composed = composed base and said = Learning.said t in
  let ideographs, letters =
    match sorted said with
    | Some (first, texts), letters -> (Printf.sprintf "\n    ~ideographs:(Sorted { first = 0x%x; text =\n    %s })" first (literal (show_sorted base texts)), letters)
    | None, _ -> (
      match by_reading t.order said with
      | [], letters -> ("", letters)
      | words, letters -> (Printf.sprintf "\n    ~ideographs:(By_reading\n    %s)" (literal words), letters))
  in
  let word (codes, elements) = let w = text base composed codes ^ "=" ^ String.concat "+" (List.map element elements) ^ " " in (w, String.length w) in
  let letters = List.map word (List.sort (fun (a, e) (b, e') -> compare (e, a) (e', b)) letters) in
  let moves =
    match if Order.moves t.order = Order.moves base then [] else Order.moves t.order with
    | [] -> ""
    | l -> Printf.sprintf " ~moves:[ %s ]" (String.concat "; " (List.map (fun (p, by) -> Printf.sprintf "(0x%x, %d)" p by) l))
  in
  Printf.sprintf "    make %S%s%s%s%s\n    %s;\n" name (usual settings) (like other) moves ideographs (literal letters)

let same ~name ~settings ~like:other = Printf.sprintf "    make %S%s%s \"\";\n" name (usual settings) (like other)
