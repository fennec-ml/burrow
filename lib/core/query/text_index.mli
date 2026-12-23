(** Indexes of texts, and the [$text] that asks them, as far as everybody has to know of them.

    What knows the words of fifteen languages and finds them again is a library of its own, [burrow.text], so that a program that searches no texts does not
    carry it. One that does says so at its beginning:

    {[
      let () = Burrow_text.install () in
      Memory.ensure_index mails ~name:"words" ~keys:(Bson.doc [ ("subject", Bson.str "text"); ("body", Bson.str "text") ]) ~unique:false ~sparse:false
    ]} *)

type asked = {
  search : string;
  language : string option;  (** if it is not the one of the index *)
  case : bool;  (** whether it counts *)
  diacritics : bool;
}
(** @canonical Burrow_core.Query.Text_index.asked *)

val asked : Bson.t -> asked
(** What [$text] is given.
    @raise Refused.Refused *)

val is_asked_in : Bson.t -> bool
(** Whether a selector has a [$text] where it may have one. *)

val not_first : unit -> 'a
(** That one stands where only the documents of a collection could be found by it.
    @raise Refused.Refused (17313) *)

(** {2 Where an index lies} *)

(** A table of strings in the order of their bytes. One on disk has it from the transaction that it is asked in, one in memory from a map. *)
type table = {
  find : string -> string option;
  from : string -> (string * string) Seq.t;  (** the entries from this key on *)
  put : string -> string -> unit;
  remove : string -> unit;
}

(** One in memory, a value that never changes. *)
type memory = {
  table : table;  (** to read *)
  edited : (table -> unit) -> memory;  (** what it is once this has written into it *)
}

(** {2 What finds something} *)

type lookup = {
  table : table;
  document : string -> Bson.t option;  (** by its id, for what the index cannot tell *)
  passed : int array;  (** for each word that is looked for how many of its entries, one for each document with it, and at the end those of words that are excluded *)
}

type found = {
  id : string;
  number : int;  (** which a document keeps as long as its texts stay the same, see {!type-t} *)
  score : float;  (** zero if nobody asked for it *)
}

type reading = { next : lookup -> (found * reading) option }
(** What is found, one after the other. With another lookup it goes on where it was, so that a cursor can wait while others write: what has come meanwhile is not
    found, and nothing twice. *)

type search = {
  words : int;  (** that are looked for *)
  score : Bson.t -> float option;  (** how well a document answers, if it does: this looks at the document and at no index *)
  count : prefix:string -> lookup -> int;
  all : prefix:string -> scored:bool -> reading;  (** in an order that says nothing: first come those that are found soonest *)
  best : prefix:string -> enough:int option -> reading;  (** the best first. [enough] says how many will do, if every one that is found is taken *)
  in_full : Bson.t;  (** what [$text] was given, with what it can be given besides as the index has it *)
  explained : unit -> Bson.t;  (** as MongoDB shows how it understood it *)
}
(** A [$text] as one index understands it. The prefix is the one of {!type-document}.

    @canonical Burrow_core.Query.Text_index.search *)

val lookup : search -> table -> (string -> Bson.t option) -> lookup
(** In which nothing was looked at yet. *)

val places : search -> int
(** How many numbers {!type-lookup} has in [passed]. *)

(** {2 An index} *)

type document = {
  id : string;
  prefix : string;  (** the values of the ordinary fields before the texts, which only a search with the same finds *)
  value : Bson.t;
  size : int;  (** of its texts in bytes, as {!type-t} says *)
}
(** @canonical Burrow_core.Query.Text_index.document *)

val prefix : Bson.t list -> string * bool
(** Of these values, and whether that is all of them: of very long ones it is the beginning. *)

type inspection = {
  terms : document -> int option;  (** how many different ones there are of this document, or nothing if the index does not have just the words that it has *)
  others : unit -> int;  (** how many documents the index has that nobody has asked for *)
}

type t = {
  keys : Bson.t;  (** as MongoDB lists them, with [_fts] and [_ftsx] in the place of the texts *)
  ordinary : (string * Bson.t) list;  (** the other fields *)
  before : int;  (** so many of them stand before the texts *)
  options : (string * Bson.t) list;  (** all that can be said of it, also what was not *)
  reads : string list option;  (** the fields, by their first names, that the texts are in, or all *)
  size : Bson.t -> int;
      (** How many bytes of text a document has.
          @raise Refused.Refused for one that no index can hold, since it says it is in a language that there is not *)
  terms : Bson.t -> (string * float) list;  (** the terms in it, each with its score: no two documents have one of them in common where the index is [unique] *)
  same : Bson.t -> Bson.t -> bool;  (** whether two documents have the same texts *)
  number : table -> string -> int option;  (** of the document with this id, if it is in it: one without any words is not *)
  write : table -> gone:string list -> come:document list -> unit;
      (** One that has changed goes and comes. Several at once are much less work than one by one. *)
  gather : pause:(unit -> unit) -> document list -> table -> without:(string -> bool) -> unit;
      (** [gather ~pause documents] is most of the work for many new ones and needs no table; [pause] is called about every millisecond. What it gives puts
          them there, but for some that have changed since, by their ids. *)
  tidy : table -> all:bool -> bool;
      (** A piece of what makes searching faster, until it says that nothing is left to do. With [all] it is as fast as can be then, and without it more can be
          gathered before that. *)
  inspect : table -> inspection;  (** whether it is as it should be. This reads all of it *)
  search : asked -> search;  (** @raise Refused.Refused for a language that there is not *)
  everything : unit -> search;  (** what finds every document that is in it, without a [$text]: for who insists on this index *)
  memory : memory;  (** an empty one *)
}
(** @canonical Burrow_core.Query.Text_index.t *)

val is_one : (string * Bson.t) list -> bool
(** Whether these keys are those of a text index. *)

val library : ((string * Bson.t) list -> options:(string * Bson.t) list -> t) option ref
(** What [Burrow_text.install] puts here. *)

val no_library : int
(** The number of the refusal without it. *)

val make : ?stored:bool -> (string * Bson.t) list -> options:(string * Bson.t) list -> t
(** Of its keys, and what was said of it.
    @param stored it is there already. Without the library it can be dropped then, and its collection be read without it: but whatever the index would have
    to be told of is refused
    @raise Refused.Refused for what MongoDB does not take, and without the library *)

val option_names : string list
