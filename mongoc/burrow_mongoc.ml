module Client = Client
module Mongod = Mongod

let install () = Burrow_db.Driver.install Driver.connect
