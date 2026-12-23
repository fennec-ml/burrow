(** The orders of the languages, for a [collation]: texts as people compare them, without case or accents if you like, and [10] after [9] in numbers.

    {[
      let any_case = Bson.(doc [ ("locale", str "en"); ("strength", int 2) ])
      let ada = Burrow_db.find_one users (Backend.query ~selector:(Bson.doc [ ("email", Bson.str "ADA@example.com") ]) ~collation:any_case ())
    ]}

    A program with [burrow] or [burrow.db] has them already. One that has nothing but [burrow.core] refuses a collation until it links [burrow.collation]
    and calls {!install}. It becomes 0.7 MB larger by it.

    Sort keys are those of ICU 57, byte for byte, as MongoDB makes them. An order is made when it is first asked for. This does not work in JavaScript. *)

val install : unit -> unit
(** From now on {!Burrow_core.Query.Collation} knows them, and so does every collection. *)

val names : unit -> string list
(** What a [locale] can be: [de], [en_US], [de@collation=phonebook], [zh_Hant], in the order of their bytes. *)
