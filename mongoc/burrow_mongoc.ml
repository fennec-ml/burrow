module Change_stream = Change_stream
module Client = Client
module Collection = Collection
module Database = Database
module Live = Live
module Mongod = Mongod
module Server = Server

let install () = Burrow_db.Driver.install Native.connect
