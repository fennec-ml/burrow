open Query

(* A machine of its own for all functions of an operation, with a memory and a stack that have nothing to do with OCaml's: see machine.h. *)
type machine

external begin_ : int -> machine = "burrow_javascript_begin"
external end_ : machine -> unit = "burrow_javascript_end"
external state : machine -> (int[@untagged]) = "burrow_javascript_state_byte" "burrow_javascript_state" [@@noalloc]
external go_on : machine -> (int[@untagged]) = "burrow_javascript_go_on_byte" "burrow_javascript_go_on" [@@noalloc]
external read : machine -> string -> (int[@untagged]) = "burrow_javascript_read_byte" "burrow_javascript_read" [@@noalloc]
external last : machine -> (int[@untagged]) = "burrow_javascript_last_byte" "burrow_javascript_last" [@@noalloc]
external call : machine -> (int[@untagged]) -> string -> bool -> (int[@untagged]) = "burrow_javascript_call_byte" "burrow_javascript_call" [@@noalloc]
external fold : machine -> (int[@untagged]) -> string -> bool -> (int[@untagged]) = "burrow_javascript_fold_byte" "burrow_javascript_fold" [@@noalloc]
external has_kept : machine -> bool = "burrow_javascript_has_kept" [@@noalloc]
external map : machine -> (int[@untagged]) -> string -> (int[@untagged]) = "burrow_javascript_map_byte" "burrow_javascript_map" [@@noalloc]
external know : machine -> string -> (int[@untagged]) = "burrow_javascript_know_byte" "burrow_javascript_know" [@@noalloc]
external ask : machine -> (int[@untagged]) -> string -> (int[@untagged]) = "burrow_javascript_ask_byte" "burrow_javascript_ask" [@@noalloc]

external ask_at : machine -> (int[@untagged]) -> (int[@untagged]) -> (int[@untagged]) -> (int[@untagged])
  = "burrow_javascript_ask_at_byte" "burrow_javascript_ask_at"
  [@@noalloc]

external code : machine -> (int[@untagged]) = "burrow_javascript_code_byte" "burrow_javascript_code" [@@noalloc]
external answer : machine -> string = "burrow_javascript_answer"
external emitted : machine -> string = "burrow_javascript_emitted"
external living : unit -> int = "burrow_javascript_living" [@@noalloc]

(* what comes back from C, as in script.c *)
let yes = 1
and mistake = 2
and not_yet = 3
and no_memory = 4

let most = 100 * 1024 * 1024

(* An update can have a function in each of its many statements: when it has read so many bytes of them there is a new machine for those that come. *)
let most_read = 8 * 1024 * 1024

(* One that was ended in the middle of something is gone, and there is a new one for who asks again: so a function knows in which one it has its number. It is
   [busy] for as long as it does something, also when it has stopped for others. *)
type t = {
  mutable machine : machine option;
  mutable begun : int;
  mutable has_read : int;
  mutable known : string list;
  busy : bool Atomic.t;
  mutable keeps : bool;
}

type func = { text : string; mutable number : int; mutable of_ : int }

let empty known = { machine = None; begun = 0; has_read = 0; known; busy = Atomic.make false; keeps = false }

let lose t machine = t.machine <- None; end_ machine

(* It stops now and then in whatever it does, so that others can go on. Who may not go on any longer hears it from [Pace.now]. *)
let rec settled t machine outcome =
  if outcome = not_yet then begin
    (try Pace.now () with e -> lose t machine; raise e);
    settled t machine (go_on machine)
  end
  else if outcome = mistake then Refused.refuse (code machine) "%s" (answer machine)
  else if outcome > mistake then begin
    lose t machine;
    Refused.refuse 139 "%s" (if outcome = no_memory then "Out of memory" else "The JavaScript engine has a defect")
  end
  else outcome = yes

let machine t =
  match t.machine with
  | Some machine -> machine
  | None ->
    let machine = begin_ most in
    t.machine <- Some machine;
    t.begun <- t.begun + 1;
    t.has_read <- 0;
    let tell bytes = ignore (settled t machine (know machine bytes)) in
    match ignore (settled t machine (state machine)); List.iter tell (List.rev t.known) with
    | () -> machine
    | exception e -> Option.iter (lose t) t.machine; raise e

let func text = { text; number = 0; of_ = 0 }

let machine_with t f =
  let size = String.length f.text + 1000 in
  if t.has_read > 0 && t.has_read + size > most_read then Option.iter (lose t) t.machine;
  let machine = machine t in
  ignore (settled t machine (read machine f.text));
  t.has_read <- t.has_read + size;
  f.number <- last machine;
  f.of_ <- t.begun;
  machine

let run t f work given =
  let machine = match t.machine with Some machine when f.of_ = t.begun -> machine | _ -> machine_with t f in
  let holds = settled t machine (work machine f.number) in
  given machine holds

(* What is [given] is read from the machine at once. Who asks while it has stopped in the middle of something else, as two writes that go by the same observer
   can, has another one for that. *)
let with_ t f work given =
  if Atomic.compare_and_set t.busy false true then begin
    match run t f work given with
    | v -> Atomic.set t.busy false; v
    | exception e -> Atomic.set t.busy false; raise e
  end
  else begin
    let own = empty t.known in
    Fun.protect ~finally:(fun () -> Option.iter end_ own.machine) (fun () -> run own (func f.text) work given)
  end

let rest t () =
  if Atomic.compare_and_set t.busy false true then begin
    Option.iter (lose t) t.machine;
    Atomic.set t.busy false
  end

let condition t text =
  let f = func text and holds _ it = it in
  with_ t f (fun _ _ -> yes) (fun _ _ -> ());
  { Script.holds = (fun doc -> let bytes = Codec.encode doc in with_ t f (fun machine n -> ask machine n bytes) holds);
    holds_at = (fun ~at ~size -> with_ t f (fun machine n -> ask_at machine n at size) holds) }

(* What is undefined, as script.h has it on its way to another function. *)
let undefined = "\xffundefined"

let rec shown : Bson.t -> Bson.t = function
  | Symbol s when s = undefined -> Null
  | Document fields -> Document (List.map (fun (name, v) -> (name, shown v)) fields)
  | Array all -> Array (List.map shown all)
  | v -> v

(* arguments go as the fields of a document, and what comes back is the only one of another *)
let called call t text =
  let f = func text in
  let given machine _ =
    if has_kept machine then t.keeps <- true;
    match Codec.decode (answer machine) with Document [ (_, v) ] -> v | _ -> Null
  in
  fun ~kept args ->
    let bytes = Codec.encode (Document (List.map (fun v -> ("", v)) args)) in
    let v = with_ t f (fun machine n -> call machine n bytes kept) given in
    if t.keeps && not kept then shown v else v

let emitting t text =
  let f = func text in
  let given machine _ =
    if has_kept machine then t.keeps <- true;
    match Codec.decode (emitted machine) with Document all -> List.map snd all | _ -> []
  in
  fun doc ->
    let bytes = Codec.encode doc in
    with_ t f (fun machine n -> map machine n bytes) given

let know t name v =
  let bytes = Codec.encode (Document [ (name, v) ]) in
  ignore (let machine = machine t in settled t machine (know machine bytes));
  t.known <- bytes :: t.known

(* What is no function though it says so is not known then. *)
let know_stored t doc =
  match (Bson.get doc "_id", Bson.get doc "value") with
  | Some (String name), Some (Code_with_scope _) ->
    let why = format_of_string "BSON type 'CodeWithScope' not supported in system.js scripts. As an alternative use 'Code'. Script _id value: '%s'" in
    Refused.refuse 4546000 why name
  | Some (String name), Some v -> ( try know t name v with Refused.Refused (139, _) -> ())
  | Some (String _), None -> Refused.refuse 10210 "value has to be set"
  | id, _ -> Refused.refuse 10209 "name has to be a string: _id: %s" (Message.value (Option.value ~default:Bson.Null id))

let begin_ ~scope ~stored =
  let t = empty [] in
  (match List.iter (fun (name, v) -> know t name v) scope; List.iter (know_stored t) stored with
   | () -> ()
   | exception e -> rest t (); raise e);
  let fold text = let fold = called fold t text in fun ~kept state all -> fold ~kept (state :: all) in
  { Script.condition = condition t; func = called call t; fold; emitting = emitting t; rest = rest t }

let install () = Script.library := Some begin_
