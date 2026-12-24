type question = { asked : Bson.t; hash : int }

let question asked = { asked; hash = Bson.hash asked }
let none = { asked = Null; hash = 0 }

(* Each question has its place and the one next to it, and takes them from those before it: that costs next to nothing where none comes
   again. *)
type t = { keeps : bool; mutable questions : question array; mutable answers : Bson.t list array; mutable in_vain : int }

let fewest = 1 lsl 8
let largest = 1 lsl 14
let bytes = 1 lsl 25
let make ~keeps = { keeps; questions = Array.make fewest none; answers = Array.make fewest []; in_vain = 0 }
let place t question = question.hash land (Array.length t.questions - 1)
let beside at = at lxor 1

let find t question =
  let at = place t question in
  let is_at at = let it = t.questions.(at) in it.hash = question.hash && Bson.same it.asked question.asked in
  if is_at at then Some t.answers.(at) else if is_at (beside at) then Some t.answers.(beside at) else None

let put t at question answer =
  t.questions.(at) <- question;
  t.answers.(at) <- answer

let grow t =
  let n = 4 * Array.length t.questions in
  t.questions <- Array.make n none;
  t.answers <- Array.make n [];
  t.in_vain <- 0

(* what has no size, because it is too much for any document, does not fit either *)
let rec fit room = function
  | [] -> room >= 0
  | doc :: rest -> room >= 0 && ( match Codec.length doc with n -> fit (room - n) rest | exception Refused.Refused _ -> false)

let keep t question answer =
  let n = Array.length t.questions in
  t.in_vain <- t.in_vain + 1;
  if t.in_vain > 2 * n && n < largest then grow t;
  (* the values that somebody asks by can be large as well *)
  if fit (bytes / Array.length t.questions) (question.asked :: answer) then begin
    let at = place t question in
    let before = t.questions.(at) in
    if before != none then put t (beside at) before t.answers.(at);
    put t at question answer
  end

let or_ask t question ask =
  match find t question with
  | Some answer -> answer
  | None -> let answer = ask () in if t.keeps then keep t question answer; answer
