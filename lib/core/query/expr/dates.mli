(** Dates: [{$year: "$at"}], [{$dateToString: {date: "$at", format: "%d.%m.%Y", timezone: "Europe/Berlin"}}],
    [{$dateDiff: {startDate: "$from", endDate: "$until", unit: "day"}}]. The calendar is in {!Calendar}, texts are in {!Date_text}. *)

val find : string -> (Term.call -> Term.t) option
(** The operator of this name, as ["$year"]. *)
