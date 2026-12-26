(* What the second argument of a query says. *)

open Js

let given options name = if nothing options then undefined else get options (text name)
let flag options name = same (given options name) (bool true)

(* An option that Burrow does not have may be one that the answer depends on. *)
let only known options =
  if not (nothing options) then
    List.iter
      (fun name ->
        let name = to_text name in
        if not (List.mem name known || same (given options name) undefined) then Refused.refuse 72 "Burrow does not have the option '%s'" name)
      (to_list (keys options))

(* The sum of two of them is an int in JavaScript too. *)
let largest = 0x3fffffff

let count options name =
  match Bson.as_float (Value.of_js (given options name)) with
  | _ when nothing (given options name) -> 0
  | Some f when f >= 0. -> int_of_float (Float.min f (float_of_int largest))
  | Some f -> Refused.refuse 2 "'%s' has to be 0 or more, and not %g" name f
  | None -> Refused.refuse 14 "'%s' has to be a number" name

let documents what v : Bson.t list =
  match Value.of_js v with Null -> [] | Array l -> l | v -> Refused.refuse 14 "%s has to be an array of documents, not %s" what (Bson.to_string v)

let stages v = documents "a pipeline" v
let filters options = match documents "arrayFilters" (given options "arrayFilters") with [] -> None | l -> Some l

let direction : Bson.t -> Bson.t = function
  | String ("asc" | "ascending") -> Int 1
  | String ("desc" | "descending") -> Int (-1)
  | v -> v

(* {a: 1}, "a", ["a", "b"], ["a", "desc"], [["a", "desc"], "b"] *)
let sort v : Bson.t =
  let field (name, v) = (name, direction v) in
  let named : Bson.t -> string * Bson.t = function
    | String name -> (name, Int 1)
    | Array [ String name; v ] -> field (name, v)
    | v -> Refused.refuse 2 "this is no way to sort: %s" (Bson.to_string v)
  in
  match Value.of_js v with
  | Null -> Document []
  | Document fields -> Document (List.map field fields)
  | Array [ String name; v ] when (match direction v with String _ -> false | _ -> true) -> Document [ field (name, v) ]
  | Array l -> Document (List.map named l)
  | v -> Document [ named v ]

let shape v = if nothing v then Bson.Document [] else Value.document v

let projection options =
  shape (match given options "projection" with v when nothing v -> given options "fields" (* Meteor's name for it *) | v -> v)

let query selector options : Backend.query =
  { selector = Value.selector selector;
    sort = sort (given options "sort");
    skip = count options "skip";
    limit = count options "limit";
    fields = projection options;
    collation = None }

let find = [ "sort"; "skip"; "limit"; "projection"; "fields"; "reactive" ]
let change = [ "sort"; "limit"; "upsert"; "arrayFilters" ]
let take = [ "sort"; "limit" ]
