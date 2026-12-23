(* Columns that a mongod 8.3.3 has compressed. What it says to whole buckets of them is in ../conformance/buckets.txt. *)
open Support

let bytes hex = String.init (String.length hex / 2) (fun i -> Char.chr (int_of_string ("0x" ^ String.sub hex (2 * i) 2)))

(* A value, and behind it a block of each form that there is: its lowest four bits, and for 7 and 8 the next four. With what was put in, a dot being
   none. *)
let blocks =
  [
    ("1", "120005000000000000008041211848040291c000",
     {|5 5 5 . 5 . 5 5 5 5 . 5 5 5 5 5 . . 5 5 5 5 5 5 . 5 5 . 5 5 5 . 5 5 5 5 5 5 . 5 5 5 5 5 5 . 5 5 5 . 5 5 . 5 5 5 5 5 5 . .|});
    ("2", "1200010000000000000080626c687868e8686800", {|1 2 1 1 . 2 1 1 2 3 2 2 3 . 2 2 3 4 3 3 4 5 . 5 6 7 6 6 7 8 7|});
    ("3", "1200ffffffffffffffff8093245f92244992e400",
     {|-1 -2 -3 -4 -5 . -7 -8 -9 -10 -11 -12 -13 -14 -15 -16 -17 -18 -19 -20 .|});
    ("4", "1200040000000000000080848888888888888800", {|4 8 12 16 20 24 28 32 36 40 44 48 52 56 60 64|});
    ("5", "02001100000062636465666768696a6b6c6d6e6f70610080454173e02010042000",
     "bcdefghijklmnopa bcdefghijklmnopk bcdefghijklmnopk bcdefghijklmnopd bcdefghijklmnopk bcdefghijklmnopk \
      bcdefghijklmnopg bcdefghijklmnopk bcdefghijklmnopk bcdefghijklmnopj bcdefghijklmnopk bcdefghijklmnopk bcdefghijklmnopm");
    ("6", "1200afffffffffffffff80f634cf933ccbf22400", {|-81 -89 -96 -104 -112 -117 -125 -131 -137 -145 -150|});
    ("7.0", "1200400000000000000080070804e20f41201000", {|64 68 72 76 . 84 88 92 96|});
    ("7.1", "1200200000000000000080179665599665591600", {|32 64 96 128 160 192 224 256 288 320|});
    ("7.2", "120000070000000000008027d9ec7ff7d7e7b300", {|1792 3072 4352 . 7424 . 11008 12800 14080|});
    ("7.3", "120000e00900000000008037ef9edeffcf9ede00", {|647168 876544 950272 1056768 . 1253376 1327104 1433600|});
    ("7.4", "120000005a000000000080478f1f3f7efcf83f00", {|5898240 6291456 6684672 7077888 7471104 7864320 .|});
    ("7.5", "02001100000062636465666768696a6b6c6d6e6170710080578f02000000000000",
     {|bcdefghijklmnapq bcdefghijklmnkpq bcdefghijklmnkpq bcdefghijklmnkpq bcdefghijklmnkpq bcdefghijklmnkpq|});
    ("7.6", "02001100000062636465666768696a6b6c6d6e6b707100806700000000003c0200",
     {|bcdefghijklmnkpq bcdefghijklmnkpq bcdefghijklmnkpq bcdefghijklmnkpq bcdefghijklmnmpq|});
    ("7.7", "02001100000062636465666768696a6b6c6d6e6b707100807700000000f0200000",
     {|bcdefghijklmnkpq bcdefghijklmnkpq bcdefghijklmnkpq bcdefghijklmnspq|});
    ("7.8", "02001100000062636465666768696a6b6c616e6f70710080870f00800200000000",
     {|bcdefghijklanopq bcdefghijklknopq bcdefghijklknopq|});
    ("7.9", "120000000000e0b79e0b80970f0000e499c80200", {|837308753438048256 1639626305236369408|});
    ("8.0", "12000c0300000000000080087878784858786800", {|780 840 900 960 996 1040 1100 1152|});
    ("8.1", "1200000000000000000280184e4e4e4e4e4e4e00",
     "144115188075855872 288230376151711744 432345564227567616 576460752303423488 \
      720575940379279360 864691128455135232 1008806316530991104 1152921504606846976");
    ("8.2", "0200110000006263646566676869676b6c6d6e6f70710080288e00000000c00900",
     {|bcdefghigklmnopq bcdefghikklmnopq bcdefghikklmnopq bcdefghikklmnopq bcdefghikklmnopq bcdefghikklmnopq bcdefghimklmnopq|});
    ("8.3", "0200110000006263646566676869616b6c6d6e6f70710080384e01000000000000",
     {|bcdefghiaklmnopq bcdefghikklmnopq bcdefghikklmnopq bcdefghikklmnopq bcdefghikklmnopq bcdefghikklmnopq|});
    ("8.4", "02001100000062636465666768696a6b6c6d6b6f707100804800000000005c0000",
     {|bcdefghijklmkopq bcdefghijklmkopq bcdefghijklmkopq bcdefghijklmkopq bcdefghijklmsopq|});
    ("8.5", "020011000000626364656667686a6a6b6c6d6e6f70710080580f020000f0400000",
     {|bcdefghjjklmnopq bcdefghkjklmnopq bcdefghkjklmnopq bcdefghmjklmnopq|});
    ("8.6", "02001100000062636465666468696a6b6c6d6e6f70710080680f00000e00000000",
     {|bcdefdhijklmnopq bcdefkhijklmnopq bcdefkhijklmnopq|});
    ("8.7", "0200110000006263646566674b2f642166236e6f707100807848c940c940a70300", {|bcdefgK/d!f#nopq bcdefghijklmnopq|});
    ("8.8", "02001100000067636465666768696a6b6c6d6e6f70710080881e01000000c01300",
     {|gcdefghijklmnopq kcdefghijklmnopq kcdefghijklmnopq kcdefghijklmnopq kcdefghijklmnopq kcdefghijklmnopq mcdefghijklmnopq|});
    ("8.9", "02001100000061636465666768696a6b6c6d6e6f70710080989e02000000000000",
     {|acdefghijklmnopq kcdefghijklmnopq kcdefghijklmnopq kcdefghijklmnopq kcdefghijklmnopq kcdefghijklmnopq|});
    ("8.10", "02001100000062636465216768696a6b6c6d6e6f70710080a85611000000000000",
     {|bcde!ghijklmnopq bcdefghijklmnopq bcdefghijklmnopq bcdefghijklmnopq bcdefghijklmnopq|});
    ("8.11", "0200110000006a636465666768696a6b6c6d6e6f70710080b85e000000e0090000",
     {|jcdefghijklmnopq kcdefghijklmnopq kcdefghijklmnopq mcdefghijklmnopq|});
    ("8.12", "02001100000061636465666768696a6b6c6d6e6f70710080c89e02000000000000",
     {|acdefghijklmnopq kcdefghijklmnopq kcdefghijklmnopq|});
    ("8.13", "02001100000062636465666768696a6b6c6d6e6f70710080d8d8f7c10000000000", {|bcdefghijklmnopq bflDfghijklmnopq|});
    ("9", "120060060000000000008009ceffc081030e3800", {|1632 1744 . 1968 2080 2192 2304|});
    ("10", "02001100000062636465666768696a6b6c6d6e6f6b7100800a00ff078000f01f00",
     {|bcdefghijklmnokq bcdefghijklmnokq bcdefghijklmnogq bcdefghijklmnokq bcdefghijklmnokq bcdefghijklmnojq|});
    ("11", "0200110000006b636465666768696a6b6c6d6e6f707100800b0000000000000000",
     {|kcdefghijklmnopq kcdefghijklmnopq kcdefghijklmnopq kcdefghijklmnopq kcdefghijklmnopq|});
    ("12", "02001100000062636465666768696a6b6c6d6b6f707100800c0000000000000000",
     {|bcdefghijklmkopq bcdefghijklmkopq bcdefghijklmkopq bcdefghijklmkopq|});
    ("13", "02001100000062636465666768696a6b6c6d616f707100800d0000400100000000",
     {|bcdefghijklmaopq bcdefghijklmkopq bcdefghijklmkopq|});
    ("14", "0200110000006b636465666768696a6b6c6d6e6f707100800e0000000000000000", {|kcdefghijklmnopq kcdefghijklmnopq|});
  ]

(* 0 to 399, of which most are in a block that only says how often the last step comes again *)
let even = "10000000000083a2aaaaaaaaaaaaaa2f0000000000000007028140201008042e0000000000000000"

(* the reading of an object whose fields have their blocks in turns, and of one that is no more *)
let objects = "f11b00000010790001000000037a000c000000107700010000000000800e00000000000000800e000000000000000000"

let show l = String.concat " " (List.map (Option.fold ~none:"." ~some:Bson.to_string) l)
let same = List.equal (Option.equal Bson.same)
let read ?(most = 1000) hex = Raw_column.read ~most (bytes hex)
let is what expected hex = check_eq what ~show ~equal:same ~expected ~got:(read hex)

let%test_unit "every form of a block" =
  let value hex word : Bson.t option =
    if word = "." then None else Some (if String.starts_with ~prefix:"02" hex then String word else Int64 (Int64.of_string word))
  in
  List.iter (fun (form, hex, values) -> is form (List.map (value hex) (String.split_on_char ' ' values)) hex) blocks

let%test_unit "a step that comes again and again" =
  is "all of them" (List.init 400 (fun n -> Some (i n))) even;
  let refused = match read ~most:399 even with _ -> false | exception Raw_column.Unknown -> true in
  check "but no more than are allowed" refused

let%test_unit "an object" = is "field by field" [ Some (d [ ("y", i 1); ("z", d [ ("w", i 1) ]) ]) ] objects

(* It comes from outside: whatever is in it, the answer are values, or that it is not known. *)
let%test_unit "what is damaged" =
  let columns = List.map bytes (even :: objects :: List.map (fun (_, hex, _) -> hex) blocks) in
  let harmless what data =
    match Raw_column.read ~most:1000 data with
    | values -> if List.length values > 1000 then fail (Printf.sprintf "%s: %d values" what (List.length values))
    | exception Raw_column.Unknown -> ()
    | exception e -> fail (Printf.sprintf "%s of %S: %s" what data (Printexc.to_string e))
  in
  let damage data =
    for at = 0 to String.length data - 1 do
      harmless "the beginning" (String.sub data 0 at);
      List.iter (fun c -> harmless "another byte" (String.mapi (fun i was -> if i = at then c else was) data)) (List.init 256 Char.chr)
    done
  in
  List.iter damage columns

let () = exit (run ())
