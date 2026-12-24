open Query

type claimed = Document of string | Value of Catalog.index * string

(* by collection, and those of one that was claimed after one of another as another one *)
type fresh = (Catalog.collection * claimed list) list

type t = {
  name : string;
  real : Write.t;
  own : Write.t; (* with a catalog and a log for itself *)
  claims : Claims.t;
  owner : Claims.owner;
  at : Snapshot.t;
  txn : [ `W ] Store.txn;
  mutable log : Oplog.added;
  mutable touched : Catalog.collection list; (* those of its own catalog, the last one first *)
  mutable claimed : fresh;
  is_over : bool Atomic.t;
}

let begin_ ~name (real : Write.t) claims at =
  let txn = Snapshot.read at (Store.draft real.store) in
  match
    let catalog = Catalog.of_draft txn and log = Oplog.of_draft real.log txn and notes = lazy (Option.get (Store.existing txn "_notes")) in
    ({ real with catalog; log; notes }, Oplog.added log txn)
  with
  | own, log -> { name; real; own; claims; owner = Claims.owner (); at; txn; log; touched = []; claimed = []; is_over = Atomic.make false }
  | exception e -> Store.abort txn; raise e

let own d = d.own
let began d = Snapshot.id d.at
let bytes d = if Atomic.get d.is_over then 0 else Store.drafted d.txn
let owner d = d.owner
let let_go d = Claims.release d.claims d.owner

let end_ d =
  if not (Atomic.exchange d.is_over true) then begin
    let_go d;
    Store.abort d.txn;
    Snapshot.release d.at
  end

let through d go f =
  let leave = Store.stay d.real.store in
  Fun.protect ~finally:leave (fun () -> if Atomic.get d.is_over then invalid_arg "Engine: this transaction is over"; go d.txn f)

let using d f = through d Store.using f

let check_whole d = Store.check_whole d.txn
let read d f = through d Store.ask (fun () -> check_whole d; f d.own.catalog (d.txn :> [ `R | `W ] Store.txn))
let has_written d = d.touched <> [] || Oplog.count d.log > 0

let names d =
  if Atomic.get d.is_over then []
  else List.filter_map (fun (c : Catalog.collection) -> if Catalog.is_own c then None else Some c.name) (Catalog.asked d.own.catalog)

(* ---- who was faster ------------------------------------------------------------------------------------------ *)

let again why = Refused.refuse 112 "Caused by :: %s :: Please retry your operation or multi-document transaction." why
let conflict () = again "Write conflict during plan execution and yielding is disabled."

let changed_since d (c : Catalog.collection) =
  again (Printf.sprintf "Unable to write to collection '%s.%s' due to catalog changes; please retry the operation" d.name c.name)

let is_taken d (c : Catalog.collection) = again (Printf.sprintf "Collection namespace '%s.%s' is already in use." d.name c.name)

(* what is known of a document that is the same there as here: it lies in the same page, or has the same bytes *)
let is_same a b table key =
  match (Store.find a table key, Store.find b table key) with
  | None, None -> true
  | Some (x : Raw.t), Some (y : Raw.t) -> x.at = y.at || (x.size = y.size && String.equal (Raw.document x) (Raw.document y))
  | _ -> false

let is_untouched a b table = Option.is_none (Store.between ~was:(a, Some table) ~now:(b, Some table))

(* Of its own catalog the numbers of tables are those of the state, and in all others the tables have other handles. *)
let table d (c : Catalog.collection) = match Catalog.numbered d.real.catalog c.number with Some table -> table | None -> changed_since d c

let check_catalog d ~was ~now collections =
  let catalog = d.real.catalog in
  let is_as_it_was (c : Catalog.collection) = Option.equal Bson.same (Catalog.definition catalog was c.name) (Catalog.definition catalog now c.name) in
  if not (Catalog.is_same catalog was now) then List.iter (fun c -> if not (is_as_it_was c) then changed_since d c) collections

(* ---- what a statement claims ----------------------------------------------------------------------------------- *)

let add_all fresh (c, what) : fresh = match fresh with (last, all) :: rest when last == c -> (c, List.rev_append what all) :: rest | _ -> (c, what) :: fresh

(* what it has made is its own *)
let guard d fresh : Catalog.guard =
  let claim c name what =
    match Claims.claim d.claims d.owner name with `Own -> () | `New -> fresh := add_all !fresh (c, [ what ]) | `Taken -> conflict ()
  in
  { document = (fun c key -> if not (Catalog.is_own c) then claim c (Claims.document c key) (Document key));
    value = (fun c index key -> if not (Catalog.is_own c) then claim c (Claims.value c index key) (Value (index, key))) }

let at_a_time = 256

let rec in_parts f = function
  | [] -> ()
  | all ->
    let rec split n part = function x :: rest when n > 0 -> split (n - 1) (x :: part) rest | rest -> (part, rest) in
    let part, rest = split at_a_time [] all in
    f part;
    Pace.now ();
    in_parts f rest

(* the ids of those that have this key in the index of a state *)
let with_key txn table key = List.of_seq (Seq.map Place.of_entry (Store.entries_of txn table (Plan.point key)))

let compare_claimed d ~now fresh =
  let of_one ((c : Catalog.collection), claimed) =
    let documents = table d c and real = (Catalog.collection d.real.catalog c.name).indexes in
    let entries was (index : Catalog.index) =
      match List.find_opt (fun (i : Catalog.index) -> i.number = index.number) real with
      | Some i -> let table = Catalog.to_write i in (index.number, if is_untouched was now table then None else Some table)
      | None -> changed_since d c
    in
    let as_it_was, changed =
      Snapshot.read d.at (fun was ->
          check_catalog d ~was ~now [ c ];
          (is_untouched was now documents, List.map (entries was) (List.filter (fun (i : Catalog.index) -> Key.guards i.spec) c.indexes)))
    in
    let one was = function
      | Document key -> if not (as_it_was || is_same was now documents key) then conflict ()
      | Value (index, key) ->
        let is_new table = let before = with_key was table key in List.exists (fun id -> not (List.mem id before)) (with_key now table key) in
        if Option.fold ~none:false ~some:is_new (List.assoc index.number changed) then conflict ()
    in
    in_parts (fun some -> Snapshot.read d.at (fun was -> List.iter (one was) some)) claimed
  in
  List.iter of_one fresh

(* Claimed first and looked for then: who commits in between has seen the claim, or is seen here. *)
let look d fresh =
  let store = d.real.store in
  if fresh <> [] && Store.newest store <> Snapshot.id d.at then Store.read store (fun now -> compare_claimed d ~now fresh)

(* ---- statements ---------------------------------------------------------------------------------------------------- *)

let write d body =
  through d Store.change @@ fun () ->
  check_whole d;
  let w = Catalog.work d.own.catalog ~log:d.log d.txn and fresh = ref [] in
  w.guard <- Some (guard d fresh);
  match
    let v = body w in
    Catalog.pack w;
    Catalog.write_texts w;
    Catalog.settle w;
    v
  with
  | v ->
    look d !fresh;
    d.claimed <- List.fold_left add_all d.claimed !fresh;
    d.log <- w.log;
    List.iter (fun after -> after ()) (List.rev w.after);
    List.iter (fun (c, _) -> if not (List.memq c d.touched) then d.touched <- c :: d.touched) w.touched;
    v
  | exception e ->
    Store.spoil d.txn e;
    (* it can have come too late with what it had written before that *)
    (match e with Refused.Refused _ -> look d !fresh | _ -> ());
    raise e

(* ---- the end --------------------------------------------------------------------------------------------------------- *)

let make d w (c : Catalog.collection) =
  if Option.is_some (Catalog.find w c.name) then is_taken d c;
  Collections.make_like d.real w c

(* The documents are read some at a time, so that others who begin in the same state need not wait. *)
let changes d ~was (c : Catalog.collection) f =
  let read f = Snapshot.read d.at f in
  let rec go changes = match read (fun _ -> Between.next changes) with [] -> () | some -> f some; go changes in
  Option.iter go (read (fun at -> Store.between ~was:(at, was) ~now:(d.txn, c.records)))

(* Where nobody else has written nothing has to be compared. *)
let bring_documents d (w : Write.work) (c : Catalog.collection) =
  let was = if Catalog.is_own c then None else Some (table d c) in
  let real = Catalog.collection d.real.catalog c.name in
  let as_it_was table = Snapshot.read d.at (fun at -> is_untouched at w.txn table) in
  let same = Option.fold ~none:true ~some:as_it_was was in
  let others_in = if was = None then [] else List.filter (fun (i : Catalog.index) -> Key.guards i.spec && not (as_it_was (Catalog.to_write i))) real.indexes in
  let gained = ref [] in
  let key_of = function Some raw, _ | None, Some raw -> Raw.key raw | None, None -> raise Store.Damaged in
  let compare some = Snapshot.read d.at (fun at -> List.iter (fun it -> if not (is_same at w.txn (Option.get was) (key_of it)) then conflict ()) some) in
  let one ((before, after) as it) =
    Catalog.keep_pace w;
    let entries = Write.put_in_place d.real w real ~key:(key_of it) (Option.map Write.copy_of before) (Option.map Write.copy_of after) in
    if others_in <> [] then gained := List.rev_append (List.filter (fun (i, _) -> List.memq i others_in) (Entries.guarded entries)) !gained
  in
  changes d ~was c (fun some -> if not same then compare some; List.iter one some);
  Catalog.is_about w real;
  if !gained <> [] then Catalog.settle w;
  let is_alone (index, key) = Seq.length (Seq.take 2 (Entries.with_key w index key)) < 2 in
  if not (List.for_all is_alone !gained) then conflict ()

let bring d (w : Write.work) =
  through d Store.change @@ fun () ->
  if Oplog.kept d.real.log <> Oplog.kept d.own.log then conflict ();
  let made, there = List.partition Catalog.is_own (List.rev d.touched) in
  Snapshot.read d.at (fun was -> check_catalog d ~was ~now:w.txn there);
  (* What was changed and changed back is in the log, too, and whoever follows that would lose what somebody else has made of it. *)
  compare_claimed d ~now:w.txn d.claimed;
  List.iter (make d w) made;
  List.iter (bring_documents d w) (made @ there);
  w.log <- Oplog.bring d.real.log w.txn w.log ~from:(d.own.log, d.txn, d.log)
