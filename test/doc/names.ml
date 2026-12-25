(* What the examples speak of without saying where it is from. Each of these has whatever type is asked of it: the compiler looks at the functions and their
   arguments, and at what they give back. Nothing of it is run. *)

let ( a, about, add, added, address, adults, answer, argv, around_berlin, arrivals, ask, asked, at, b, before, begin_, berlin ) = Obj.magic 0
let ( bookings, bow_tie, but_for_case, bytes, c, cafes, calculation, catalog, centre, change, changed, client, clock, cmd, collation ) = Obj.magic 0
let ( collection, commands, commits, configuration, confirm, connect, copy, count, data, databases, db, dbs, doc, docs, document ) = Obj.magic 0
let ( documents, done_ones, e, effort, elements, ended, engine, engines, ensure_index, entry, event, fd, fields, fill, find_and_update ) = Obj.magic 0
let ( first, flow, follow, found, frozen, group_where_they_lie, here, hint, id, insert, inserted, item, jobs, jpeg, last, lines_of ) = Obj.magic 0
let ( listeners, lock, log, login, made, mail, mails, make, matching, measure, measurements, members, message, messages, meta, metrics ) = Obj.magic 0
let ( mine, net, next, now, ns, of_age, old, on_message, one_less, options, order, orders, others, out, parsed, password, path, people ) = Obj.magic 0
let ( person, pipeline, place, places, plan, posts, prices, print, profiles, q, query, queue, read, records, refresh, refuse, removed ) = Obj.magic 0
let ( replace_all, replica, response, rooms, rotate, rule, scan, search, seconds, secret, seen, selector, send, series, server ) = Obj.magic 0
let ( sessions, shoe, shop, show, snapshots, sock, sold_out, sorted, source, spec, stages, stock, store, sw, t, table, take_one, taken ) = Obj.magic 0
let ( target, task, tasks, tell_all_who_wait, tell_the_room, text, there, there_is_more, tiergarten, time, token, touched, try_again ) = Obj.magic 0
let ( twice, txn, unpack, user, users, uses, uuid, vars, w, wait, wanted, was, way, words, write ) = Obj.magic 0

(* what only Burrow itself sees of its pure part *)
open Burrow_core__
module Accumulator = Accumulator
module Held = Held
module Columnstore = Columnstore
module Custom = Custom
module Decimal_math = Decimal_math
module Densify = Densify
module Docs = Docs
module Flow = Flow
module Granularity = Granularity
module Group = Group
module Latest = Latest
module Letters = Letters
module Natural = Natural
module Notation = Notation
module Once = Once
module Reads = Reads
module Options = Options
module Pace = Pace
module Pipeline = Pipeline
module Regex = Regex
module Slide = Slide
module Sorted = Sorted
module Stage = Stage
module Term = Term
module Text = Text
module Wide = Wide
module Window = Window

(* what the pages on typed documents speak of *)
module Order = struct
  type t = { id : string; item : string; total : float; paid : bool } [@@deriving collection ~name:"orders"]
end

module Db = Burrow_sift.Typed.Make (Burrow_db)
