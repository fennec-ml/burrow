module Client = Burrow_mongoc.Client

type t = Client.t

(* of this run alone, and deleted at its end *)
let db = Printf.sprintf "burrow_collation_%d" (Unix.getpid ())
let finish t = ignore (Client.run t ~db [ ("dropDatabase", Bson.int 1) ])
let batch = 20_000
let texts_of codes = List.map (fun code -> let b = Buffer.create 8 in List.iter (fun c -> Buffer.add_utf_8_uchar b (Uchar.of_int c)) code; Buffer.contents b) codes

let rec insert t name = function
  | [] -> ()
  | docs ->
    let now = List.filteri (fun i _ -> i < batch) docs and later = List.filteri (fun i _ -> i >= batch) docs in
    ignore (Client.run t ~db [ ("insert", Bson.str name); ("documents", Bson.array now) ]);
    insert t name later

let keep t name values =
  (try ignore (Client.run t ~db [ ("drop", Bson.str name) ]) with Query.Refused.Refused (26, _) -> ());
  insert t name (List.mapi (fun i v -> Bson.doc [ ("_id", Bson.int i); ("text", Bson.str v) ]) values)

(* at the fourth level, and with small and capital in the third one, so that all of an element shows *)
let collation locale =
  Bson.doc
    [ ("locale", Bson.str locale); ("strength", Bson.int 4); ("caseFirst", Bson.str "lower"); ("alternate", Bson.str "non-ignorable"); ("caseLevel", Bson.bool false);
      ("numericOrdering", Bson.bool false); ("normalization", Bson.bool false); ("backwards", Bson.bool false) ]

let sort_keys ?(with_ = Bson.fields (collation "en")) t locale codes =
  let keys = Array.make (List.length codes) "" in
  keep t "texts" (texts_of codes);
  let command =
    [ ("find", Bson.str "texts"); ("sort", Bson.doc [ ("text", Bson.int 1) ]); ("projection", Bson.doc [ ("key", Bson.doc [ ("$meta", Bson.str "sortKey") ]) ]);
      ("collation", Bson.doc (("locale", Bson.str locale) :: List.remove_assoc "locale" with_)); ("allowDiskUse", Bson.bool true) ]
  in
  Client.batches (Client.any t) Read ~db ~size:batch command
    (List.iter (fun doc ->
         match (Bson.get doc "_id", Bson.get doc "key") with
         | Some (Int i), Some (Array [ String key ]) -> keys.(i) <- key
         | _ -> failwith (Bson.to_string doc)));
  Array.to_list keys

(* what is usual in a language, as MongoDB writes it *)
let settings t locale =
  let command = Bson.doc [ ("find", Bson.str "texts"); ("filter", Bson.doc [ ("text", Bson.str "") ]); ("collation", Bson.doc [ ("locale", Bson.str locale) ]) ] in
  let answer = Client.run t ~db [ ("explain", command); ("verbosity", Bson.str "queryPlanner") ] in
  Bson.fields (Option.get (Option.bind (Bson.get answer "queryPlanner") (fun plan -> Bson.get plan "collation")))

(* U+0001 has no weight and stands for nothing, so it only keeps two characters apart *)
let pairs t locale characters =
  let of_ c = List.hd (texts_of [ [ c ] ]) in
  let known name = Bson.str ("$" ^ name) in
  let expr name args = Bson.doc [ (name, Bson.array args) ] in
  let find pipeline more =
    Client.all (Client.any t) Read ~db
      ([ ("aggregate", Bson.str "characters"); ("pipeline", Bson.array pipeline); ("collation", collation locale) ] @ more)
  in
  keep t "characters" (List.map of_ characters);
  let literal v = Bson.doc [ ("$literal", v) ] in
  (* first those that are not the same next to all others as they are apart from them, then with which ones *)
  let gap = "\u{f0000}" in
  let all = literal (Bson.str (String.concat gap (List.map of_ characters) ^ gap)) in
  let put replacement = Bson.doc [ ("$replaceAll", Bson.doc [ ("input", known "$all"); ("find", Bson.str gap); ("replacement", replacement) ]) ] in
  let apart = expr "$concat" [ Bson.str "\001"; known "text"; Bson.str "\001" ] in
  let some = find [ Bson.doc [ ("$match", Bson.doc [ ("$expr", expr "$ne" [ put (known "text"); put apart ]) ]) ] ] [ ("let", Bson.doc [ ("all", all) ]) ] in
  let ids = List.filter_map (fun doc -> Bson.get doc "_id") some in
  let differs a b =
    let between s = expr "$concat" [ a; Bson.str s; b ] in
    Bson.doc [ ("$filter", Bson.doc [ ("input", known "$all"); ("as", Bson.str "one"); ("cond", expr "$ne" [ between ""; between "\001" ]) ]) ]
  in
  let found =
    find
      [ Bson.doc [ ("$match", Bson.doc [ ("_id", Bson.doc [ ("$in", Bson.array ids) ]) ]) ];
        Bson.doc [ ("$project", Bson.doc [ ("text", Bson.int 1); ("before", differs (known "$one") (known "text")); ("behind", differs (known "text") (known "$one")) ]) ] ]
      [ ("let", Bson.doc [ ("all", literal (Bson.array (List.map (fun c -> Bson.str (of_ c)) characters))) ]) ]
  in
  let code = function Bson.String s -> Uchar.to_int (Uchar.utf_decode_uchar (String.get_utf_8_uchar s 0)) | v -> failwith (Bson.to_string v) in
  let list doc name = match Bson.get doc name with Some (Array l) -> List.map code l | _ -> [] in
  List.sort_uniq compare
    (List.concat_map
       (fun doc ->
         let c = code (Option.get (Bson.get doc "text")) in
         List.map (fun b -> [ b; c ]) (list doc "before") @ List.map (fun b -> [ c; b ]) (list doc "behind"))
       found)
