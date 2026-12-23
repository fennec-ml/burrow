(* How many words, twice, with one more if they are all of it, and below that the place of the weight. *)
type string_ = int

let bits = 20
let string_ ~weight ~length ~whole = (((length lsl 1) lor Bool.to_int whole) lsl bits) lor weight
let weight string = string land ((1 lsl bits) - 1)
let length string = string lsr (bits + 1)
let is_whole string = (string lsr bits) land 1 = 1

type strings = { each : string_ array; longest : int }

let strings each =
  let longest = ref 0 in
  for at = 1 to Array.length each - 1 do if length each.(at) > length each.(!longest) then longest := at done;
  { each; longest = !longest }

(* 1 + 1/2 + 1/4 ..., which soon is 2 *)
let sums = Array.init 54 (fun times -> 2. -. ldexp 1. (1 - times))
let of_times times = if times < Array.length sums then sums.(times) else 2.

(* The product is not rounded before it is added, which is how the last digits come out as MongoDB's. *)
let add weights score string times =
  let part = (0.5 *. float times /. float (length string)) +. 0.5 in
  if weight string >= Array.length weights then Varint.malformed ();
  Float.fma (weights.(weight string) *. of_times times *. part) (if is_whole string then 1.1 else 1.) score

let of_string weights string times = add weights 0. string times

(* The last bit depends on the order: it is that of the strings. *)
let of_places weights { each; longest } { Postings.longest = times; others } =
  let rec go score times others =
    match others with
    | (string, _) :: _ when string >= Array.length each -> Varint.malformed ()
    | (string, n) :: others when times = 0 || string < longest -> go (add weights score each.(string) n) times others
    | _ when times > 0 -> go (add weights score each.(longest) times) 0 others
    | _ -> score
  in
  go 0. times others
