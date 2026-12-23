let met = 1
let excluded = 2
let bit at = if at < 60 then 4 lsl at else 0

type word = { postings : Postings.reader; at : int; says : int }
type candidate = { number : int; score : float; said : int; is_likely : bool }

let size = Documents.at_once

type t = {
  said : int array;
  scores : float array;
  longest : int array;  (* how often the word at hand, in all its forms, is in the longest string *)
  others : (int * int) list array;  (* and in others, where few are *)
  mutable low : int;  (* the first and the last document that has any word: of a rare one there are few in a window *)
  mutable high : int;
}

let make () =
  { said = Array.make size 0; scores = Array.make size 0.; longest = Array.make size 0; others = Array.make size []; low = size; high = -1 }

(* ---- one word ------------------------------------------------------------------------------------------------------- *)

let read_form t documents ~first ~scored ~removed ~passed { postings; at; says } =
  let next = first + size and last = ref t.high in
  let entries = ref (Postings.skip postings first) in
  if Postings.document postings < next then t.low <- Int.min t.low (Postings.document postings - first);
  while Postings.document postings < next do
    let number = Postings.document postings in
    let slot = number - first in
    if (not removed) || Documents.is_there (Lazy.force documents) number then begin
      t.said.(slot) <- t.said.(slot) lor says;
      if scored then begin
        t.longest.(slot) <- t.longest.(slot) + Postings.longest postings;
        match Postings.others postings with [] -> () | others -> t.others.(slot) <- Postings.join_others t.others.(slot) others
      end
    end;
    last := slot;
    incr entries;
    Postings.next postings
  done;
  t.high <- Int.max t.high !last;
  passed.(at) <- passed.(at) + !entries

(* What a word adds depends on all its forms in the document. *)
let add_scores t documents weights ~first =
  for slot = t.low to t.high do
    let longest = t.longest.(slot) in
    match t.others.(slot) with
    | [] ->
        if longest > 0 then begin
          t.scores.(slot) <- t.scores.(slot) +. Score.of_string weights (Documents.longest documents (first + slot)) longest;
          t.longest.(slot) <- 0
        end
    | others ->
        t.scores.(slot) <- t.scores.(slot) +. Score.of_places weights (Documents.strings documents (first + slot)) { longest; others };
        t.longest.(slot) <- 0;
        t.others.(slot) <- []
  done

(* ---- all of them -------------------------------------------------------------------------------------------------------- *)

let candidates t ~first ~likely =
  let found = ref [] in
  for slot = t.high downto t.low do
    let said = t.said.(slot) in
    if said <> 0 then begin
      if said land excluded = 0 then found := { number = first + slot; score = t.scores.(slot); said; is_likely = said land likely = likely } :: !found;
      t.said.(slot) <- 0;
      t.scores.(slot) <- 0.
    end
  done;
  t.low <- size;
  t.high <- -1;
  !found

let read t documents ~first ~weights ~removed ~passed ~likely words =
  let word forms =
    List.iter (read_form t documents ~first ~scored:(weights <> None) ~removed ~passed) forms;
    Option.iter (fun weights -> add_scores t (Lazy.force documents) weights ~first) weights
  in
  List.iter word words;
  candidates t ~first ~likely
