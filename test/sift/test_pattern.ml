open Burrow_sift

let takes re = 
  let codec = Sift.(pattern re string) in
  fun s -> Result.is_ok (Sift.decode codec (Bson.str s))

(* burrow's own $regex, which knows far more *)
let database re = 
  let c = Minimongo.create () in
  fun s ->
    ignore (Minimongo.insert c (Bson.doc [ ("_id", Bson.str "a"); ("s", Bson.str s) ]));
    let found = Memory.count c (Bson.doc [ ("s", Bson.doc [ ("$regex", Bson.str re) ]) ]) = 1 in
    ignore (Memory.remove c (Bson.doc []));
    found

let of_numbers parts numbers = String.concat "" (List.map (fun n -> parts.((n land max_int) mod Array.length parts)) numbers)

let steps =
  [| "a"; "b"; "."; "[ab]"; "[^a]"; "[a-c]"; "ü"; "[ä-ü]"; "\\."; "\\d"; "\\w"; "a+"; "b*"; "c?"; "[ab]+"; ".*"; "\\d+"; "a{2}"; "b{1,}"; "[a-c]{0,2}"; "[\\w-]"; "-" |]

let letters = [| "a"; "b"; "c"; "."; "ü"; "ä"; "1"; "2"; "-"; "_"; "🦊"; " "; "\n"; "aa"; "bb" |]

let%prop "a pattern takes what $regex takes, wherever it begins and ends" = fun (from_start : bool) (to_end : bool) (pattern : int list) (texts : int list list) ->
  let re = (if from_start then "^" else "") ^ of_numbers steps pattern ^ if to_end then "$" else "" in
  let takes = takes re and database = database re in
  (* in the database [$] is also before a newline at the very end *)
  List.for_all (fun text -> let s = of_numbers letters text in String.ends_with ~suffix:"\n" s || takes s = database s) ([] :: texts)

let%test "one with more steps than a number has bits" =
  let re = "^" ^ String.concat "" (List.init 70 (fun i -> if i mod 3 = 0 then "a?" else "a")) ^ "$" in
  let takes = takes re in
  List.for_all (fun n -> takes (String.make n 'a') = (n >= 46 && n <= 70)) [ 0; 29; 30; 31; 45; 46; 47; 59; 60; 61; 69; 70; 71; 90 ]
  && not (takes (String.make 50 'a' ^ "b"))

let%test "no text makes it slow: each letter is looked at once" =
  let takes = takes "^a*a*a*a*a*a*a*a*b$" and long = String.make 200_000 'a' in
  let began = Sys.time () in
  (not (takes long)) && takes (long ^ "b") && Sys.time () -. began < 2.

let%test "what it does not know is told where it is written" =
  let told re = match Sift.(pattern re string) with _ -> "" | exception Invalid_argument why -> why in
  List.for_all (fun (re, part) -> Hunt_unit.contains (told re) part)
    [ ("(a|b)", "("); ("a|b", "|"); ("[ab", "a [ without its ]"); ("\\bden", "\\b"); ("a{", "a { without its }"); ("a{x}", "number of times"); ("*a", "*"); ("a\\", "a \\ at the end"); ("[a-\\d]", "a range") ]
