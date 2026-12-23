(* See text_entries.ml. *)

type 'i t = { index : 'i; search : Text_index.search; met : (string * Bson.t) list; prefix : string; beside : Matcher.t }

let choose _ _ _ _ = Refused.refuse 27 "text index required for $text query"
