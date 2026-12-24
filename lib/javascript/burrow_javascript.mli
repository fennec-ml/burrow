(** Functions in JavaScript, as MongoDB has them in [$where], [$function] and [$accumulator].

    A program that wants them calls {!install} at its beginning, and links the library [burrow.javascript] for it. All kinds of databases have them then; one
    without it refuses them.

    {[
      let () = Burrow_javascript.install ()

      let dear orders = Burrow_db.find orders (Backend.query ~selector:(Bson.doc [ ("$where", Bson.str "this.price * this.count > 100") ]) ())
    ]}

    They run in QuickJS, and find there what a [mongod] has as well: [NumberLong], [ObjectId], [tojson] and the others, but nothing of the world outside. All
    functions of one operation share their variables, and the next operation sees none of them. One that goes on for ever lets others do their work, and ends
    when its operation is ended. One that wants more than 100 MB is refused. What they have is given back when the operation is over.

    A function is asked of each document, which takes much longer than any other condition. It is asked last, of those that the others have left. *)

val install : unit -> unit
(** Several times are as good as once. *)

val living : unit -> int
(** How many operations there are just now whose functions have some memory. *)
