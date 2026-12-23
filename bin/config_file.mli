(** A configuration file as [mongod] has it: YAML, or the JSON that is a part of it, or the [name = value] of long ago.

    {v
    storage:
      dbPath: /var/lib/burrow
    net:
      port: 27017
    v}

    Of YAML it knows what such a file needs: names, texts, numbers, comments and quotes, and no lists. *)

val parse : string -> (string * Bson.t) list
(** What is given, by the keys that {!Options} have.
    @raise Options.Wrong *)

val read : string -> (string * Bson.t) list
(** From a file. *)
