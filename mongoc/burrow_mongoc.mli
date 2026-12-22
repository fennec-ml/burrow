(** [mongodb://] addresses for {!Burrow_db}, through MongoDB's own C driver, which is built in.

    {[
      let () = Burrow_mongoc.install ()
      (* and from here on *)
      let db = Burrow_db.connect ~sw "mongodb://localhost/shop"
    ]}

    Options that the driver knows, like [maxPoolSize] or [readPreference], go into the address. *)

val install : unit -> unit

module Client = Client
module Mongod = Mongod
