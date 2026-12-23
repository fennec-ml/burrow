(** Whether the documents of a collection can be read, and its indexes say of them what they should.

    {[
      let found = Engine.check db people in
      if not (Check.is_sound found) then List.iter print_endline found.wrong
    ]} *)

type index = {
  spec : Query.Key.spec;
  entries : int;
  multikey : bool;
  wrong : string list;  (** in words, none if all is well *)
}

type t = {
  documents : int;
  unreadable : int;  (** how many others cannot be read, and at least one where a part of the file is damaged that has some of them *)
  invalid : int;  (** how many do not fit the validation of the collection *)
  wrong : string list;  (** besides what is wrong with the indexes *)
  indexes : index list;  (** those that can be used; there is one of the [_id] only where the documents do not lie by it *)
}

val is_sound : t -> bool

(**/**)

val collection : _ Catalog.work -> Catalog.collection -> t
(** Reads every document, and looks for each of its entries. *)
