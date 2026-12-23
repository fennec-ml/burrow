(** Text indexes and [$text], as version 3 of MongoDB has them: the words of a text by their stems in fifteen languages, phrases, and a score.

    A program that searches texts calls {!install} at its beginning, and links the library [burrow.text] for it. All kinds of databases can do it then, the one
    in memory, the one on disk and the server; one without it refuses such indexes.

    {[
      let () = Burrow_text.install ()

      (* the mails of a box about tea, the best first *)
      let score = Bson.doc [ ("score", Bson.doc [ ("$meta", Bson.str "textScore") ]) ] in
      Mails.find db ~sort:score ~limit:20 (Bson.doc [ ("box", Int 1); ("$text", Bson.doc [ ("$search", Bson.str "tea -coffee \"earl grey\"") ]) ])
    ]}

    The stems are those of the Snowball project, see [lib/text/stem/LICENSE]. *)

val install : unit -> unit
(** Several times are as good as once. *)
