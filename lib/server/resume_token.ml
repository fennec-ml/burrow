open Burrow
open Query

type t = { time : Clock.time; after_end : bool; places : (string * Clock.time) list }

let hex = Printf.sprintf "%02X"
let hex_time (seconds, i) = Printf.sprintf "%08X%08X" seconds i
let hex_text s = String.concat "" (List.map (fun c -> hex (Char.code c)) (List.of_seq (String.to_seq s))) ^ "00"

let to_bson t =
  let places = List.map (fun (db, time) -> hex_text db ^ hex_time time) t.places in
  Bson.doc [ ("_data", String (String.concat "" ("82" :: hex_time t.time :: (if t.after_end then "01" else "00") :: places))) ]

let bytes data =
  let digit c = match c with '0' .. '9' -> Char.code c - 48 | 'a' .. 'f' -> Char.code c - 87 | 'A' .. 'F' -> Char.code c - 55 | _ -> -1 in
  let n = String.length data in
  if n mod 2 = 1 || String.exists (fun c -> digit c < 0) data then Refused.refuse 9 "resume token string was not a valid hex string";
  String.init (n / 2) (fun i -> Char.chr ((16 * digit data.[2 * i]) + digit data.[(2 * i) + 1]))

let time_at s at =
  let number at = Int32.to_int (String.get_int32_be s at) land 0xFFFFFFFF in
  (number at, number (at + 4))

let rec places_from s at =
  match String.index_from_opt s at '\000' with
  | Some e when String.length s >= e + 9 -> (String.sub s at (e - at), time_at s (e + 1)) :: places_from s (e + 9)
  | _ -> []

let of_bson token =
  match Bson.get token "_data" with
  | Some (String "") -> Refused.refuse 40649 "invalid empty resume token"
  | Some (String data) ->
    let s = bytes data in
    if String.length s < 9 || s.[0] <> '\x82' then Refused.refuse 15 "the resume token ends too early, or is none";
    let ours = String.length s >= 10 && (s.[9] = '\000' || s.[9] = '\001') in
    { time = time_at s 1; after_end = ours && s.[9] = '\001'; places = (if ours then places_from s 10 else []) }
  | _ -> Refused.refuse 40647 "Bad resume token: _data of missing or of wrong type. Expected string, got %s" (Shown.value token)
