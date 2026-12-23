(** Dates as text, in both directions.

    {[
      Query.Date_text.format "%d.%m.%Y %H:%M" (Query.Calendar.zone "+01:00") 1772600767089L = "04.03.2026 06:06"
      && Query.Date_text.read Query.Calendar.utc "March 4, 2026 5:06 am" = Some 1772600760000L
    ]} *)

val format : string -> Calendar.zone -> int64 -> string
(** With [%Y %m %d %H %M %S %L %j %u %w %U %V %G %z %Z %b %B %%]. For many dates, apply it to the format once.
    @raise Refused.Refused with 18535 and 18536 for a format that is none, and with 18537 for a year that has not four digits. *)

val iso : int64 -> string
(** ["2026-03-04T05:06:07.089Z"].
    @raise Refused.Refused with 18537 if the year has not four digits. *)

val read_iso : string -> int64 option
(** What {!iso} writes, also with another fraction of a second or none, without seconds, or without a time at all, and with the
    distance to UTC in place of the [Z]: [+01:00], [+0100] or [+01]. *)

val read_format : string -> Calendar.zone -> string -> int64 option
(** The date in a text that is written like the format: all of {!format}'s but [%w] and [%U]. The zone is that of a text without one; if a
    text has its own, it has to be {!Calendar.utc}. *)

val read : Calendar.zone -> string -> int64 option
(** The date in a text in any of the usual forms: ISO 8601, those of mails, of JavaScript, of web servers, [3/4/2026] (March 4),
    [4.3.2026], [4 March 2026] or [March 4th, 2026, 5pm]. MongoDB also understands words that count from the rest of the text ("noon",
    "tomorrow", "+1 day"), seconds since 1970 ("@1772600767") and the names of zones that no clock has had since then ("PMT"); these
    are not known here. *)

val weekday : string -> int option
(** From 0, Sunday: ["Mon"], ["monday"]. *)
