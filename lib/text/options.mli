(** What is said of a text index when it is made, in MongoDB's words, and how it is listed.
    {[
      let { Options.keys; ordinary; _ } = Options.read [ ("box", Bson.int 1); ("body", Bson.str "text") ] ~options:[] in
      keys = Bson.doc [ ("box", Bson.int 1); ("_fts", Bson.str "text"); ("_ftsx", Bson.int 1) ] && ordinary = [ ("box", Bson.int 1) ]
    ]} *)

type t = {
  keys : Bson.t;  (** with [_fts] and [_ftsx] in the place of the texts, whose names are among the weights *)
  ordinary : (string * Bson.t) list;
  before : int;  (** so many of the ordinary keys stand before the texts *)
  options : (string * Bson.t) list;  (** all of them *)
  fields : Fields.t;
}

val read : (string * Bson.t) list -> options:(string * Bson.t) list -> t
(** The keys can be those of a list, as [mongorestore] sends them.
    @raise Query.Refused.Refused *)
