(** Text indexes and [$text], as version 3 of MongoDB has them: the words of a text by their stems in fifteen languages, phrases, and a score.

    A program that searches texts calls {!install} at its beginning, and links the library [burrow.text] for it. All kinds of databases can do it then, the one
    in memory, the one on disk and the server; one without it refuses such indexes.

    {[
      let () = Burrow_text.install ()

      (* the mails of a box about tea, the best first *)
      let about_tea box =
        let score = Bson.(doc [ ("score", doc [ ("$meta", str "textScore") ]) ]) in
        let selector = Bson.(doc [ ("box", int box); ("$text", doc [ ("$search", str "tea -coffee \"earl grey\"") ]) ]) in
        Burrow_db.find mails (Backend.query ~selector ~sort:score ~limit:20 ())
    ]}

    The stems are those of the Snowball project, see [lib/text/stem/LICENSE]. *)

val install : unit -> unit
(** Several times are as good as once. *)
