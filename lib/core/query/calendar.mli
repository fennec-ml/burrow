(** Dates: the calendar behind the date expressions. Times are milliseconds since 1970, in UTC. JavaScript has 32 bits for the days:
    enough for 5.8 million years, while its own dates end after 275,760.

    {[
      let berlin = Query.Calendar.zone "+01:00" in
      Query.Calendar.trunc berlin Month ~bin:1L ~week_start:0 1772600767089L (* 2026-02-28T23:00:00Z: it was March there *)
    ]} *)

type parts = { year : int; month : int; day : int; hour : int; minute : int; second : int; millisecond : int }

type zone = {
  ahead : int64 -> int;  (** by how many milliseconds its clocks are ahead of UTC at a time *)
  is_summer : int64 -> bool;  (** whether they show summer time then *)
}
(** @canonical Burrow_core.Query.Calendar.zone *)

val utc : zone

val zone : string -> zone
(** ["UTC"], an offset like ["+02:00"], or a name like ["Europe/Berlin"] when {!zones} knows it.
    @raise Refused.Refused with 40485 for any other. *)

val zones : (string -> zone option) ref
(** Looks up a named zone. [Burrow_system.install] has it read those of the machine. In JavaScript there are none unless you set this. *)

val now : (unit -> int64) ref
(** The clock behind [$$NOW] and [$currentDate], in milliseconds. [burrow] and [burrow.db] have set it, and so does [Burrow_system.install]. With js_of_ocaml
    a program sets it itself, with the library [unix]:
    {[
      Query.Calendar.now := fun () -> Int64.of_float (Unix.gettimeofday () *. 1000.)
    ]} *)

val timestamp : unit -> Bson.t
(** Of now, and another one each time. *)

val stamp : Bson.t -> Bson.t
(** A document that is inserted, or takes the place of another: its empty timestamps, which are there to be filled in, are of
    now. Those of [_id] and of the documents inside it stay. *)

(** {1 Local time} *)

val parts : zone -> int64 -> parts

val of_parts : zone -> parts -> int64
(** A month 13 is January of the next year, and so on for every part. *)

val global : from:int64 -> zone -> int64 -> int64
(** When clocks in the zone show a time, which is given as if it were in UTC. If they do so twice, because summer ends, it is the one that
    is in summer or not just as [from] is: the date that something is added to, or 1970-01-01 for one that is made of its parts. If they
    never do, because they were put forward, it is what they would have shown without that. *)

val days_of : int -> int -> int -> int
(** [days_of year month day]: how many days that is after 1970-01-01. *)

val civil : int -> int * int * int
(** The other way: the year, the month and the day. *)

(** {1 Weeks} *)

val day_of_week : zone -> int64 -> int
(** 1 is Sunday. *)

val iso_day_of_week : zone -> int64 -> int
(** 1 is Monday. *)

val day_of_year : zone -> int64 -> int

val week : zone -> int64 -> int
(** Weeks begin on Sunday; the days before the first one are in week 0. *)

val iso_week : zone -> int64 -> int * int
(** The week, which begins on Monday, and the year it counts in: the one with the Thursday of that week. *)

val days_of_iso : int -> int -> int -> int
(** [days_of_iso year week day]: as {!days_of}. *)

val weekday : int -> int
(** Of a day after 1970-01-01: 0 is Sunday. *)

(** {1 Units of time} *)

type unit_ = Year | Quarter | Month | Week | Day | Hour | Minute | Second | Millisecond

val unit_ : string -> unit_
(** ["day"].
    @raise Refused.Refused with 9 for a word that is none. *)

val size : unit_ -> int64
(** In months, in days, or in milliseconds: of what one of them has a number of that is always the same. *)

val is_clock : unit_ -> bool
(** Whether that is in milliseconds. *)

val origin : unit_ -> week_start:int -> int
(** The day after 1970-01-01 from which on they are counted: the first of 2000, and for weeks the first one that begins one. *)

val add : zone -> unit_ -> int64 -> int64 -> int64
(** [add zone unit amount date]. The 31st plus a month is the last day of that month, and a day more is the same time on the next, even if clocks
    were changed in between. *)

val diff : zone -> unit_ -> week_start:int -> int64 -> int64 -> int64
(** How many times the unit begins between the two. [week_start] counts from 0, Sunday. *)

val trunc : zone -> unit_ -> bin:int64 -> week_start:int -> int64 -> int64
(** When the unit that the date is in began, or the [bin] of so many of them; those are counted from 2000. For many dates, give the date
    last: the rest is then worked out once. *)
