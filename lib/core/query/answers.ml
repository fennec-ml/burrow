type question = { asked : Bson.t; hash : int }

let question asked = { asked; hash = Bson.hash asked }
let none = { asked = Null; hash = 0 }

(* A question can be at one of so many places. If all of them are taken it takes one, whichever it is: that costs next to nothing where no question comes again.
   With fewer places some of a thousand questions would always drive each other out. *)
let ways = 8

type t = { keeps : bool; mutable questions : question array; mutable answers : Bson.t list array; mutable taken : int }

let fewest = 1 lsl 8
let largest = 1 lsl 14
let bytes = 1 lsl 25
let make ~keeps = { keeps; questions = Array.make fewest none; answers = Array.make fewest []; taken = 0 }

(* where it is, or -1 *)
let place_of t question =
  let first = question.hash land (Array.length t.questions - ways) in
  let rec look at =
    let it = t.questions.(at) in
    if it.hash = question.hash && Bson.same it.asked question.asked then at else if at + 1 = first + ways then -1 else look (at + 1)
  in
  look first

let find t question = match place_of t question with -1 -> None | at -> Some t.answers.(at)

let place_for t question =
  let first = question.hash land (Array.length t.questions - ways) in
  let rec look at = if at = first + ways then first + (question.hash lsr 20 land (ways - 1)) else if t.questions.(at) == none then at else look (at + 1) in
  look first

let grow t =
  let n = 4 * Array.length t.questions in
  t.questions <- Array.make n none;
  t.answers <- Array.make n [];
  t.taken <- 0

(* what has no size, because it is too much for any document, does not fit either *)
let rec fit room = function
  | [] -> room >= 0
  | doc :: rest -> room >= 0 && ( match Codec.length doc with n -> fit (room - n) rest | exception Refused.Refused _ -> false)

let keep t question answer =
  let n = Array.length t.questions in
  if 2 * t.taken > n && n < largest then grow t;
  (* the values that somebody asks by can be large as well *)
  if fit (bytes / Array.length t.questions) (question.asked :: answer) then begin
    let at = place_for t question in
    if t.questions.(at) == none then t.taken <- t.taken + 1;
    t.questions.(at) <- question;
    t.answers.(at) <- answer
  end

let or_ask t question ask =
  match find t question with
  | Some answer -> answer
  | None -> let answer = ask () in if t.keeps then keep t question answer; answer
