type t = {
  server : Server.t;
  locale : string;
  order : Order.t;
  primaries : (int, unit) Hashtbl.t;  (* all that are in use, to tell where one ends in a sort key *)
  own : (int list, (int * int) list) Hashtbl.t;  (* what the server's order has and [order] did not have at first *)
  mutable unclear : (int list * string * string) list;  (* texts with keys that nobody can read before more is known, see [learn] *)
}

let settings locale : Settings.t =
  { locale; strength = 4; case_first = Lower; case_level = false; numeric_ordering = false; alternate = Non_ignorable; max_variable = Punct; normalization = false;
    backwards = false }

let start server locale order = { server; locale; order; primaries = Hashtbl.create 100_000; own = Hashtbl.create 1000; unclear = [] }
let said t = List.sort compare (List.of_seq (Hashtbl.to_seq t.own))
let known t primary = Hashtbl.replace t.primaries (Order.moved t.order primary) ()
let key t = Sort_key.make t.order (settings t.locale)
let apart t text = let cs, n = Text.characters t.order text in Array.to_list (Array.sub cs 0 n)

let hexadecimal s = String.concat "" (List.map (fun c -> Printf.sprintf "%02x" (Char.code c)) (List.of_seq (String.to_seq s)))

let rec begins text part = match (text, part) with _, [] -> true | a :: text, b :: part -> a = b && begins text part | [], _ -> false
let rec has text part = begins text part || match text with _ :: rest -> has rest part | [] -> false

(* Asks for these texts, and takes those that are not as [order] has them for something that it does not know yet. Gives them back. Of a text
   only the last weight can be a new one, but for [names]. *)
let learn ?(names = false) t codes =
  let ours = key t in
  (* The shorter ones first, for they explain some of the longer ones. What cannot be read is tried again when more weights are known. What
     has such a text in it waits too, unless there is nothing else that could be read: then the first of them is. *)
  let rec go ?(patient = true) found wrong =
    let step (found, unclear) ((codes, text, theirs) as one) =
      if ours text = theirs then (found, unclear)
      else if if patient then List.exists (fun (part, _, _) -> has codes part) unclear else found <> [] then (found, one :: unclear)
      else
        match Reading.elements ~anywhere:names t.order t.primaries theirs with
        | elements ->
          Order.define t.order codes elements;
          if ours text <> theirs then failwith (Printf.sprintf "%s: misread the sort key of %S, %s" t.locale text (hexadecimal theirs));
          Hashtbl.replace t.own codes elements;
          (codes :: found, unclear)
        | exception Reading.Unclear _ -> (found, one :: unclear)
    in
    match List.fold_left step ([], []) wrong with
    | more, [] -> t.unclear <- []; more @ found
    | [], unclear when patient -> go ~patient:false found (List.rev unclear)
    | [], unclear -> t.unclear <- List.rev unclear; found
    | more, unclear -> go (more @ found) (List.rev unclear)
  in
  let texts = Server.texts_of codes in
  let wrong = List.filter (fun (text, theirs) -> ours text <> theirs) (List.combine texts (Server.sort_keys t.server t.locale codes)) in
  let by_length (a, _, _) (b, _, _) = List.compare_lengths a b in
  go [] (List.stable_sort by_length (t.unclear @ List.map (fun (text, theirs) -> (apart t text, text, theirs)) wrong))

let finish t =
  ignore (learn t []);
  let line (_, text, theirs) = Printf.sprintf "\n  %S, %s" text (hexadecimal theirs) in
  if t.unclear <> [] then failwith (Printf.sprintf "%s: nobody can read these sort keys:%s" t.locale (String.concat "" (List.map line t.unclear)))

let rec in_parts n f l = if l = [] then [] else let now, later = (List.filteri (fun i _ -> i < n) l, List.filteri (fun i _ -> i >= n) l) in f now @ in_parts n f later

(* The texts of two characters that are more than these, and then the longer ones that begin or end with such. *)
let learn_longer ?names t characters =
  let rec grow found =
    if found <> [] then grow (in_parts 200_000 (learn ?names t) (List.concat_map (fun text -> List.concat_map (fun c -> [ text @ [ c ]; c :: text ]) characters) found))
  in
  let first = learn ?names t (Server.pairs t.server t.locale characters) in
  let known = Hashtbl.of_seq (Seq.map (fun c -> (c, ())) (List.to_seq characters)) in
  let is_of_these text = List.length text > 1 && List.for_all (Hashtbl.mem known) text in
  grow (List.sort_uniq compare (first @ List.filter is_of_these (List.map fst (said t))))
