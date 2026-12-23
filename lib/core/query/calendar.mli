(** Dates: the calendar behind the date expressions. Times are milliseconds since 1970, in UTC. *)

type parts = { year : int; month : int; day : int; hour : int; minute : int; second : int; millisecond : int }
type zone = int64 -> int64  (** the milliseconds a zone is ahead of UTC at a time *)

val utc : zone

val zone : string -> zone
(** ["UTC"], an offset like ["+02:00"], or a name like ["Europe/Berlin"] when {!zones} knows it. *)

val zones : (string -> zone option) ref
(** Looks up a named zone. Burrow's engine reads the system's; a browser has none unless you set one. *)

val now : (unit -> int64) ref
(** The clock behind [$$NOW] and [$currentDate]. Burrow's engine sets it; in a browser, set it to yours. *)

val timestamp : unit -> Bson.t
(** Of now, and another one each time. *)

val stamp : Bson.t -> Bson.t
(** A document that is inserted, or takes the place of another: its empty timestamps, which are there to be filled in, are of
    now. Those of [_id] and of the documents inside it stay. *)

val parts : zone -> int64 -> parts

val of_parts : zone -> parts -> int64
(** A month 13 is January of the next year, and so on for every part. *)

val day_of_week : zone -> int64 -> int
(** 1 is Sunday. *)

val day_of_year : zone -> int64 -> int

val week : zone -> int64 -> int
(** Weeks begin on Sunday; the days before the first one are in week 0. *)

val iso_week : zone -> int64 -> int * int
(** The week and the year it counts in. *)

type unit_ = Year | Quarter | Month | Week | Day | Hour | Minute | Second | Millisecond

val unit_ : string -> unit_

val add : zone -> unit_ -> int64 -> int64 -> int64
(** [add zone unit amount date]. The 31st plus a month is the last day of that month. *)

val diff : zone -> unit_ -> week_start:int -> int64 -> int64 -> int64
(** How many times the unit begins between the two. [week_start] counts from 0, Sunday. *)

val trunc : zone -> unit_ -> bin:int -> week_start:int -> int64 -> int64

val format : zone -> string -> int64 -> string
(** With [%Y %m %d %H %M %S %L %j %u %w %U %V %G %z %Z %b %B %%]. *)

val iso : int64 -> string
(** ["2026-03-04T05:06:07.089Z"]. *)

val read : ?format:string -> zone -> string -> int64 option
