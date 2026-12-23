type t = {
  server : Server.t;
  locale : string;
  order : Order.t;
  primaries : (int, unit) Hashtbl.t;  (* all that are in use, to tell where one ends in a sort key *)
  mutable said : (int list * (int * int) list) list;  (* what the server's order has and [order] did not have at first *)
  mutable unclear : (int list * string * string) list;  (* texts with keys that nobody can read before more is known, see [learn] *)
}

let settings locale : Query.Collation.settings =
  { locale; strength = 4; case_first = Lower; case_level = false; numeric_ordering = false; alternate = Non_ignorable; max_variable = Punct; normalization = false;
    backwards = false }

let start server locale order = { server; locale; order; primaries = Hashtbl.create 100_000; said = []; unclear = [] }
let known t primary = Hashtbl.replace t.primaries (Order.moved t.order primary) ()
let key t = Sort_key.make t.order (settings t.locale)
let apart t text = let cs, n = Text.characters t.order text in Array.to_list (Array.sub cs 0 n)

let hexadecimal s = String.concat "" (List.map (fun c -> Printf.sprintf "%02x" (Char.code c)) (List.of_seq (String.to_seq s)))

let rec begins text part = match (text, part) with _, [] -> true | a :: text, b :: part -> a = b && begins text part | [], _ -> false
let rec has text part = begins text part || match text with _ :: rest -> has rest part | [] -> false

(* Asks for these texts, and takes those that are not as [order] has them for something that it does not know yet. Gives them back. *)
let learn t codes =
  let ours = key t in
  (* The shorter ones first, for they explain some of the longer ones. What cannot be read is tried again when more weights are known. What
     has such a text in it waits too, unless there is nothing else that could be read: then the first of them is. *)
  let rec go ?(patient = true) found wrong =
    let step (found, unclear) ((codes, text, theirs) as one) =
      if ours text = theirs then (found, unclear)
      else if if patient then List.exists (fun (part, _, _) -> has codes part) unclear else found <> [] then (found, one :: unclear)
      else
        match Reading.elements t.order t.primaries theirs with
        | elements ->
          Order.define t.order codes elements;
          if ours text <> theirs then failwith (Printf.sprintf "%s: misread the sort key of %S, %s" t.locale text (hexadecimal theirs));
          t.said <- (codes, elements) :: List.remove_assoc codes t.said;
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
let learn_longer t characters =
  let rec grow found =
    if found <> [] then grow (in_parts 200_000 (learn t) (List.concat_map (fun text -> List.concat_map (fun c -> [ text @ [ c ]; c :: text ]) characters) found))
  in
  let first = learn t (Server.pairs t.server t.locale characters) in
  grow (List.sort_uniq compare (first @ List.filter_map (fun (text, _) -> if List.length text > 1 then Some text else None) t.said))
