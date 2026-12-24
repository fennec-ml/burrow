(** {!Minimongo} as a {!Backend.S}, which {!Burrow_db} is as well: so whatever is written for one kind of database can be tried in memory.

    {[
      module Stock (Db : Backend.S) = struct
        let empty_shelves items = Db.count items Bson.(doc [ ("stock", int 0) ])
      end

      module In_a_test = Stock (Memory)
    ]} *)

include Backend.S with type collection = Minimongo.t
