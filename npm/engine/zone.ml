let day = 86_400_000.

(* "1/2/2026, GMT+01:00", only "GMT" for no difference, and long ago also "GMT+00:53:28" *)
let ahead shown =
  let at = String.index shown 'T' + 1 in
  if at = String.length shown then 0L
  else
    let seconds =
      match List.map int_of_string (String.split_on_char ':' (String.sub shown (at + 1) (String.length shown - at - 1))) with
      | [ h; m; s ] -> (((h * 60) + m) * 60) + s
      | [ h; m ] -> ((h * 60) + m) * 60
      | _ -> 0
    in
    Int64.of_int (1000 * if shown.[at] = '-' then -seconds else seconds)

(* Asking is slow. A day has one answer for all of its times, unless the clocks are changed on it. *)
let of_format format =
  let days = Table.create () in
  let ask ms = ahead Js.(to_text (meth format "format" [| float ms |])) in
  fun ms ->
    let ms = Int64.to_float ms in
    let number = Float.floor (ms /. day) in
    let all_day =
      match Table.find_opt days number with
      | Some known -> known
      | None ->
        let first = ask (number *. day) in
        let known = if Int64.equal first (ask ((number *. day) +. day -. 1.)) then Some first else None in
        Table.replace days number known;
        known
    in
    match all_day with Some answer -> answer | None -> ask ms

(* JavaScript takes "europe/berlin" for "Europe/Berlin", and MongoDB does not *)
let is_written_so format name =
  let known = Js.(to_text (get (meth format "resolvedOptions" [||]) (text "timeZone"))) in
  String.equal known name || not (String.equal (String.lowercase_ascii known) (String.lowercase_ascii name))

let zones = Table.create ()

let find name =
  match Table.find_opt zones name with
  | Some zone -> zone
  | None ->
    let zone =
      match Js.(make (expr "Intl.DateTimeFormat") [| text "en"; obj [| ("timeZone", text name); ("timeZoneName", text "longOffset") |] |]) with
      | format when is_written_so format name -> Some (of_format format)
      | _ | (exception _) -> None
    in
    Table.replace zones name zone;
    zone
