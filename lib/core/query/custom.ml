open Refused

let shown (v : Bson.t) = if v == Fold.missing then "MISSING" else Message.closely v
let kind (v : Bson.t) = if v == Fold.missing then "missing" else Schema.type_name v

let text name =
  let wrong () = refuse 4544702 "$accumulator '%s' must be a String or Code" name in
  let computed () = refuse 4544701 "$accumulator '%s' must be a constant expression" name in
  Func.text ~wrong ~computed

let check (name, (v : Bson.t)) =
  match (name, v) with
  | ("init" | "accumulate" | "merge" | "finalize"), v -> ignore (text name v)
  | ("initArgs" | "accumulateArgs"), _ | "lang", String "js" -> ()
  | "lang", String _ -> refuse 4544705 "$accumulator only supports lang: 'js'"
  | "lang", v -> refuse 4544704 "$accumulator lang must be a string; found: %s" (kind v)
  | name, _ -> refuse 4544706 "$accumulator got an unexpected field: %s" name

let arguments code name : Bson.t -> Bson.t list = function Array l -> l | v -> refuse code "$accumulator %s must evaluate to an array: %s" name (shown v)

(* The function is called for so many documents at a time, for its state has to come back from JavaScript behind the last one, and to go there again. *)
let at_a_time = 1000

let accumulator ?(vars = Vars.none) (arg : Bson.t) =
  let scripts = Script.of_ vars.scripts in
  let given = match arg with Document given -> given | v -> refuse 4544703 "$accumulator expects an object as an argument; found: %s" (kind v) in
  let read ((name, v) as field) =
    check field;
    if String.ends_with ~suffix:"Args" name then Some (name, Expr.compile ~vars v) else None
  in
  let expressions = List.filter_map read given in
  let need code name all = match List.assoc_opt name all with Some v -> v | None -> refuse code "$accumulator missing required argument '%s'" name in
  let init = Script.func scripts (text "init" (need 4544707 "init" given)) in
  let accumulate = Script.fold scripts (text "accumulate" (need 4544708 "accumulate" given)) in
  ignore (need 4544709 "merge" given);
  let args = need 4544710 "accumulateArgs" expressions in
  let finalize = Option.map (fun v -> Script.func scripts (text "finalize" v)) (List.assoc_opt "finalize" given) in
  let of_key key =
    match List.assoc_opt "initArgs" expressions with
    | None -> []
    | Some e -> arguments 4544711 "initArgs" (Expr.run e (match key with Bson.Document _ -> key | _ -> Document []))
  in
  let make key =
    let state = ref (init (of_key key)) and waiting = ref [] and n = ref 0 in
    let settle () =
      if !n > 0 then state := accumulate !state (List.rev !waiting);
      waiting := [];
      n := 0
    in
    let add args = waiting := args :: !waiting; incr n; if !n = at_a_time then settle () in
    { Fold.add; result = (fun () -> settle (); match finalize with Some finalize -> finalize [ !state ] | None -> !state) }
  in
  ((fun doc -> Bson.Array (arguments 4544712 "accumulateArgs" (Expr.run args doc))), make)
