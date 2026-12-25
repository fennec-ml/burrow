open Query

(* the number is that of its texts, and one that another branch has found has none *)
type known = { key : string; number : int option; score : float option }

(* It goes on where the index is or, where that does not have them in the order that is wanted, with those that are known by now. *)
type at = Reading of { reading : Text_index.reading; left : int } | Known of known list
type rest = { plan : Way.plan; scored : bool; at : at }
type found = { raw : Raw.t; score : float option; behind : rest }

let rest { behind; _ } = match behind.at with Reading { left = 0; _ } | Known [] -> None | _ -> Some behind
let held rest = match rest.at with Reading _ -> 0 | Known all -> List.fold_left (fun n (it : known) -> n + 128 + String.length it.key) 0 all

(* ---- in a transaction ------------------------------------------------------------------------------------------- *)

type t = {
  txn : [ `R | `W ] Store.txn;
  records : Store.db;
  plan : Way.plan;
  scored : bool;
  words : Catalog.index Text_way.t;
  text : Text_index.t;
  lookup : Text_index.lookup;
  matches : Raw.t -> bool;  (* what else is asked of what the texts find *)
  mutable last : string;  (* the document that was looked at last, *)
  mutable documents : int;  (* how many there were, *)
  mutable matched : int;  (* and how many of them are what is looked for *)
}

let searched (plan : Way.plan) = Option.get plan.text

let fetch t key =
  if not (String.equal key t.last) then t.documents <- t.documents + 1;
  t.last <- key;
  Store.find t.txn t.records key

let start (w : _ Catalog.work) records ({ plan; look } : Way.t) ~scored =
  let words = (searched plan).words in
  let txn = (w.txn : _ Store.txn :> [ `R | `W ] Store.txn) and text = Option.get words.index.spec.text in
  let passed = Array.make (Text_index.places words.search) 0 and decode = Raw.decode ?only:(Matcher.paths words.beside) in
  let rec t =
    { txn;
      records;
      plan;
      scored;
      words;
      text;
      lookup = { table = Texts.table w words.index; document; passed };
      matches = (fun raw -> Matcher.is_all words.beside || Matcher.matches words.beside (decode raw));
      last = "";
      documents = 0;
      matched = 0 }
  and document id = Catalog.keep_pace w; Option.map (Raw.decode ?only:text.reads) (fetch t id) in
  let tell look = Effort.read look passed ~documents:t.documents; Effort.matched look t.matched in
  Option.iter (fun look -> let _ : unit -> unit = Store.hold txn (fun () -> tell look) in ()) look;
  t

(* what the index has found, each with the way to the next *)
let from t (reading : Text_index.reading) =
  Seq.unfold (fun (reading : Text_index.reading) -> Option.map (fun (found, next) -> ((found, next), next)) (reading.next t.lookup)) reading

let document t ((found : Text_index.found), next) =
  match fetch t found.id with
  | Some raw when t.matches raw ->
    t.matched <- t.matched + 1;
    Some (raw, { key = found.id; number = Some found.number; score = (if t.scored then Some found.score else None) }, next)
  | _ -> None

(* ---- as the index has them ---------------------------------------------------------------------------------------- *)

(* those that the index knows well enough *)
let pass_over t skip found =
  let count i it = if i < skip then t.matched <- t.matched + 1; it in
  Seq.drop skip (Seq.mapi count found)

let read t reading ~skip ~left =
  let found = from t reading in
  let documents = if Matcher.is_all t.words.beside then Seq.filter_map (document t) (pass_over t skip found) else Seq.drop skip (Seq.filter_map (document t) found) in
  let give i (raw, ({ score; _ } : known), reading) = { raw; score; behind = { plan = t.plan; scored = t.scored; at = Reading { reading; left = left - i - 1 } } } in
  Seq.mapi give (Seq.take left documents)

(* ---- in another order ------------------------------------------------------------------------------------------------ *)

(* whether this is still what is looked for, and how well it answers now *)
let still t { key; number; score } raw =
  if number <> None && t.text.number t.lookup.table key = number then if t.matches raw then Some score else None
  else
    let doc = Raw.decode raw in
    let has_prefix =
      match Key.text_document t.words.index.spec t.text ~id:key doc with Some { prefix; _ } -> String.starts_with ~prefix:t.words.prefix prefix | None -> false
    in
    match t.words.search.score doc with
    | Some score when has_prefix && Matcher.matches t.words.beside doc -> Some (if t.scored then Some score else None)
    | _ -> (
      match (searched t.plan).others with Some (selector, _) when Matcher.matches selector doc -> Some None | _ -> None)

let rec known t ~again all () =
  match all with
  | [] -> Seq.Nil
  | it :: others -> (
    let raw = if again then fetch t it.key else Store.find t.txn t.records it.key in
    match Option.bind raw (fun raw -> Option.map (fun score -> (raw, score)) (if again then still t it raw else Some it.score)) with
    | None -> known t ~again others ()
    | Some (raw, score) -> Seq.Cons ({ raw; score; behind = { plan = t.plan; scored = t.scored; at = Known others } }, known t ~again others))

(* Of each only its key is kept, and what it is sorted by. *)
let sorted t (q : Observer.query) others =
  let only = List.filter_map (fun (name, _) -> if name == Scored.field then None else Some name) (Sorter.fields q.order) in
  let decode = Raw.decode ~only in
  let with_document raw (known : known) = (known, Scored.put known.score (decode raw)) in
  let seen = Hashtbl.create 64 in
  let of_texts (raw, (known : known), _) =
    if others <> None then Hashtbl.replace seen known.key ();
    with_document raw known
  in
  let of_others raw =
    let key = Raw.key raw in
    if Hashtbl.mem seen key then None else Some (with_document raw { key; number = None; score = None })
  in
  let texts = Seq.filter_map (document t) (from t (t.words.search.all ~prefix:t.words.prefix ~scored:t.scored)) in
  let others = Seq.concat_map List.to_seq (Option.value ~default:Seq.empty others) in
  let first = Sorter.sort_by ~limit:(Observer.wanted q) q.order snd (Seq.append (Seq.map of_texts texts) (Seq.filter_map of_others others)) in
  List.of_seq (Seq.map fst (Seq.drop q.skip (List.to_seq first)))

(* ---- queries ------------------------------------------------------------------------------------------------------------ *)

let find w records (way : Way.t) (q : Observer.query) ~others () =
  let t = start w records way ~scored:q.scored in
  let { Text_way.search; prefix; beside; _ } = t.words and left = if q.limit = 0 then max_int else q.limit in
  match ((searched way.plan).others, Sorter.fields q.order) with
  | None, [] -> read t (search.all ~prefix ~scored:q.scored) ~skip:q.skip ~left ()
  | None, [ (name, _) ] when name == Scored.field ->
    let enough = if Matcher.is_all beside then Some (Observer.wanted q) else None in
    read t (search.best ~prefix ~enough) ~skip:q.skip ~left ()
  | branches, _ -> known t ~again:false (sorted t q (Option.map (fun (selector, plan) -> others selector plan) branches)) ()

let go_on w (c : Catalog.collection) records { plan; scored; at } =
  let index = (searched plan).words.index in
  if not (Catalog.has w c index) then Refused.refuse 175 "the index %s was dropped while a cursor was reading it" index.spec.name;
  let t = start w records (Way.again w c plan) ~scored in
  match at with Reading { reading; left } -> read t reading ~skip:0 ~left | Known all -> known t ~again:true all

let count w records (way : Way.t) =
  let { Plan.words = { search; prefix; beside; _ }; others } = searched way.plan in
  if others = None && Matcher.is_all beside then Some (search.count ~prefix (start w records way ~scored:false).lookup) else None
