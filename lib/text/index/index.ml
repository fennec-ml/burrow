type document = { id : string; prefix : string; value : Bson.t }

(* all words of some documents with the numbers from [first] on, in order *)
let lists fields ~first documents =
  let all = Hashtbl.create 1024 in
  let list word =
    match Hashtbl.find_opt all word with
    | Some list -> list
    | None ->
        let list = Postings.writer () in
        Postings.restart list ~base:first;
        Hashtbl.add all word list;
        list
  in
  let next = ref first in
  let add cache { id; prefix; value } =
    let { Analysis.strings; words; odd } = Analysis.of_document cache fields value in
    let own word = if prefix = "" then word else prefix ^ word in
    if words = [] then None
    else begin
      let once = [ (Score.longest (Array.of_list strings), 1) ] in
      List.iter (fun ((word : Analysis.word), places) -> Postings.add (list (own word.key)) !next (if places = once then [] else places)) words;
      if odd then Postings.add (list (own Term.odd)) !next [];
      incr next;
      Some (id, strings)
    end
  in
  let documents = Analysis.with_cache (fun cache -> List.filter_map (add cache) documents) in
  (documents, List.sort (fun (a, _) (b, _) -> String.compare a b) (List.of_seq (Hashtbl.to_seq all)))

(* The joining of parts keeps up with the documents that come, for each is joined a few times only. *)
let work words = List.fold_left (fun n (word, list) -> n + String.length word + Buffer.length (Postings.bytes list)) 8192 words * 8

let add fields table documents =
  let shelf = Shelf.read table in
  let languages = ref [] in
  let note { value; _ } = Fields.iter fields value (fun _ ~weight:_ (l : Language.t) -> if not (List.mem l.name !languages) then languages := l.name :: !languages) in
  List.iter note documents;
  match lists fields ~first:(Shelf.next shelf) documents with
  | [], _ -> ()
  | documents, words -> Shelf.save table (Shelf.settle table (Shelf.add table shelf documents ~languages:!languages words) ~work:(work words))

let remove table id = Shelf.save table (Shelf.remove table (Shelf.read table) id)
let at_a_time = 16 * 1024 * 1024

let tidy table =
  match Shelf.one_part table (Shelf.read table) ~work:at_a_time with
  | None -> true
  | Some shelf ->
      Shelf.save table shelf;
      false
