open Query

let explained (search : Search.t) () =
  let strings l = Bson.Array (List.map Bson.str l) and phrases l = List.map (fun (phrase : Search.phrase) -> phrase.text) l in
  Bson.doc
    [ ("terms", strings (Term.Set.elements (Option.value ~default:search.terms search.exact)));
      ("negatedTerms", strings (Term.Set.elements search.not_terms));
      ("phrases", strings (phrases search.phrases));
      ("negatedPhrases", strings (phrases search.not_phrases)) ]

let in_full (fields : Fields.t) ({ search; language; case; diacritics } : Text_index.asked) =
  let language = Option.value ~default:fields.language.name language in
  Bson.doc [ ("$search", String search); ("$language", String language); ("$caseSensitive", Bool case); ("$diacriticSensitive", Bool diacritics) ]

let finding ?(every = false) (fields : Fields.t) search ~in_full : Text_index.search =
  let query prefix = { Finding.fields; search; prefix; every } in
  { words = Term.Set.cardinal search.terms;
    score = One.score fields search;
    count = (fun ~prefix lookup -> Finding.count (query prefix) lookup);
    all = (fun ~prefix ~scored -> Finding.all (query prefix) ~scored);
    best = (fun ~prefix ~enough -> Finding.best (query prefix) ~enough);
    in_full;
    explained = explained search }

let search (fields : Fields.t) ({ search; language; case; diacritics } as asked : Text_index.asked) =
  let known name =
    match Language.of_name name with Some language -> language | None -> Refused.refuse 2 "unsupported language: \"%s\" for text index version 3" name
  in
  finding fields (Search.make ~case ~diacritics ~language:(Option.fold ~none:fields.language ~some:known language) search) ~in_full:(in_full fields asked)

let everything (fields : Fields.t) () =
  let score doc = if One.terms fields doc = [] then None else Some 0. in
  { (finding fields ~every:true (Search.make ~language:fields.language "") ~in_full:Null) with score }

let make keys ~options : Text_index.t =
  let { Options.keys; ordinary; before; options; fields } = Options.read keys ~options in
  { keys;
    ordinary;
    before;
    options;
    reads = Fields.first_names fields;
    size = Fields.size fields;
    terms = (fun doc -> One.terms fields doc);
    same = Fields.same fields;
    number = Index.number;
    write = Index.write fields;
    gather = Index.gather fields;
    tidy = Index.tidy;
    inspect = Inspection.inspect fields;
    search = search fields;
    everything = everything fields;
    memory = Table.in_memory }

let install () = Text_index.library := Some make
