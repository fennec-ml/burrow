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
  unreadable : int;  (** how many of them cannot be read *)
  invalid : int;  (** how many the validation of the collection does not take, which were there before it *)
  wrong : string list;  (** besides what is wrong with the indexes *)
  indexes : index list;  (** those that can be used; there is one of the [_id] only where the documents do not lie by it *)
}

val is_sound : t -> bool

val collection : _ Catalog.work -> Catalog.collection -> t
(** Reads every document, and looks for each of its entries. *)
