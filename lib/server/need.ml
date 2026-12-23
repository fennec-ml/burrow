type t =
  | On_cluster of string
  | On_database of { db : string; action : string }
  | On_collection of { db : string; name : string; action : string }
  | Anything_in of string
  | Anything_on of { db : string; name : string }
  | One_of of t list

let at db name action = On_collection { db; name; action }

let rec allowed_by rights = function
  | On_cluster action -> Privilege.on_the_cluster rights action
  | On_database { db; action } -> Privilege.on_database rights ~db action
  | On_collection { db; name; action } -> Privilege.on_collection rights ~db ~name action
  | Anything_in db -> Privilege.somewhere_in rights ~db
  | Anything_on { db; name } -> Privilege.something_on rights ~db ~name
  | One_of needs -> List.exists (allowed_by rights) needs

(* [None] for who has to log in first *)
let rights (server : Server.t) (peer : Peer.t) =
  match peer.account with
  | Some account when account.there -> Some account.rights
  | Some _ -> None
  | None -> if peer.local && server.tuning.localhost_exception && not (Accounts.exist server.accounts) then Some Accounts.for_the_first else None

let is_free (server : Server.t) = not (Accounts.required server.accounts)

let is_met (ask : Ask.t) need =
  is_free ask.server || match rights ask.server ask.peer with Some rights -> allowed_by rights need | None -> false
