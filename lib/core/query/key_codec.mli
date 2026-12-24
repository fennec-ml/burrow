(** Values as bytes that sort as the values do: [String.compare (encode a) (encode b)] has the sign of [Bson.compare a b],
    for every type. Equal values have equal bytes, whatever kind of number they are, and no encoding is the beginning of
    another, so that several in a row sort field by field.

    {[
      let key values = String.concat "" (List.map Query.Key_codec.encode values) in
      key Bson.[ str "Berlin"; int 9 ] < key Bson.[ str "Berlin"; float 10.5 ]
    ]} *)

val encode : Bson.t -> string
(** {!Path.empty}, the inside of an empty array, comes right before null. *)

val bracket : int -> string * string
(** The encodings of one {!Bson.type_rank} are from the first of these on, and before the second. *)

val beginning : string -> string
(** What the encodings of all texts begin with that begin with this one. *)

val nan : string

val complement : string -> string
(** For a descending field: the order turned around. *)

val successor : string -> string option
(** The first string after all that begin with this one: what lies between the two is one value, or whatever has it in front. *)
