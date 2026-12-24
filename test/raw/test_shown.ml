(* What a projection shows of a document: the C that copies it against the OCaml that says what it means. *)
open Support

(* what C does itself, or nothing *)
external encoded : Shown.t -> Raw.t -> string = "burrow_shown_encode"
external at_the_end : Raw.t list -> int -> Raw.t list = "burrow_test_at_the_end"

let pick = Random_bson.pick
let names = [ "a"; "b"; "c"; "k"; "0"; "1"; "seven77"; "eighty88"; "a name that is longer than eight" ]
let path () = String.concat "." (List.init (1 + Random.int 3) (fun _ -> pick names))
let count () = Bson.Int (pick [ -3; -2; -1; 1; 2; 3 ])

let rec field ~keep () : string * Bson.t =
  match Random.int 12 with
  | 0 | 1 -> (path (), d [ ("$slice", if Random.bool () then count () else Array [ count (); Int (1 + Random.int 3) ]) ])
  | 2 -> (pick names, d [ ("$elemMatch", if Random.bool () then d [ Random_bson.operator 1 ] else Random_bson.selector 1) ])
  | 3 when keep -> (path () ^ ".$", Int 1)
  | 4 -> ("_id", Bool (Random.bool ()))
  | 5 -> (path (), d (List.init (1 + Random.int 2) (fun _ -> field ~keep ())))
  | _ -> (path (), if keep then Int 1 else Int 0)

let projection () = let keep = Random.int 3 > 0 in d (List.init (1 + Random.int 4) (fun _ -> field ~keep ()))
let query ?collation ?selector projection = Observer.query (Backend.query ?selector ~fields:projection ?collation ())

(* any that asks for nothing impossible *)
let rec some_query () =
  match query ?collation:(if Random.int 4 = 0 then pick collations else None) ~selector:(Random_bson.selector 2) (projection ()) with
  | q when Query.Projection.copies q.projection -> q
  | _ | (exception Query.Refused.Refused _) -> some_query ()

let answer f = match f () with v -> Ok v | exception Query.Refused.Refused (code, _) -> Error code
let said = function Ok doc -> show doc | Error code -> string_of_int code

(* each way says of these the same as who decodes them, and C does so many of them itself *)
let look q raws =
  let shown = Option.get (Shown.of_query q) and by_ocaml = Observer.project q in
  let agree raw =
    let doc = Raw.decode raw in
    let expected = answer (fun () -> by_ocaml doc) in
    let same what got =
      if said got <> said expected then
        failwith (Printf.sprintf "%s %s, asked by %s: %s, not %s" what (show doc) (show (Query.Matcher.source q.selector)) (said got) (said expected))
    in
    let text = encoded shown raw in
    if text <> "" then same "copied of" (Ok (Codec.decode text));
    same "as BSON" (answer (fun () -> Codec.decode (Shown.encode shown raw)));
    same "as a value" (answer (fun () -> Shown.decode shown raw));
    text <> ""
  in
  List.length (List.filter agree raws)

let with_documents docs f =
  with_table (fun txn table ->
      List.iteri (fun n doc -> L.put txn table (key n) doc) docs;
      f (at_the_end (all txn table ()) 0))

let%test_unit "copied from where it lies it is what the projection makes of the document" =
  Random.init 11;
  with_documents (List.init 300 (fun _ -> Codec.encode (Random_bson.document 4))) (fun found ->
      let in_c = List.init 400 (fun _ -> look (some_query ()) found) in
      check "nearly always" (List.fold_left ( + ) 0 in_c * 10 > 300 * 400 * 9))

let%test_unit "of a broken one what can be read is the same, and nobody reads behind it" =
  Random.init 7;
  let broken _ =
    let bytes = Bytes.of_string (Codec.encode (Random_bson.document 3)) in
    for _ = 0 to Random.int 3 do Bytes.set_uint8 bytes (Random.int (Bytes.length bytes)) (Random.int 256) done;
    Bytes.to_string bytes
  in
  with_documents (List.init 2000 broken) (fun found ->
      let can_be_read raw = match Raw.decode raw with _ -> true | exception Codec.Malformed _ -> false in
      let whole, others = List.partition can_be_read found in
      check "some of both" (List.length whole > 200 && List.length others > 200);
      for _ = 1 to 40 do
        let q = some_query () in
        ignore (look q whole);
        let shown = Option.get (Shown.of_query q) in
        let either f raw = match f shown raw with _ -> () | exception (Codec.Malformed _ | Query.Refused.Refused _) -> () in
        List.iter (either Shown.encode) others;
        List.iter (either Shown.decode) others
      done)

let%test_unit "what would take C too long, or too many levels, is done all the same" =
  let rec nested n : Bson.t = if n = 0 then d [ ("b", Int 1); ("c", Int 2) ] else Array [ Int n; nested (n - 1) ] in
  let deep = List.map (fun n -> Codec.encode (d [ ("a", nested n) ])) [ 1; 50; 120; 197; 198 ] in
  with_documents deep (fun found -> List.iter (fun n -> check "deep" (look (query (d [ ("a.b", Int n) ])) found >= 4)) [ 0; 1 ]);
  let fields n = List.init n (fun k -> ("f" ^ string_of_int k, Bson.Int 0)) in
  let wide = Codec.encode (d (fields 150_000)) in
  with_documents [ wide ] (fun found ->
      let done_in_c n = look (query (d (("none", Int 0) :: fields n))) found = 1 in
      check "few" (done_in_c 10);
      check "many" (not (done_in_c 120));
      check "more than there is room for" (not (done_in_c 200)))
