(* Numbers that are the same to the last digit on every machine: some of them are the keys of an index, and a file can be opened on another one. *)
open Hunt_unit
open Burrow_core
open Query

(* nothing of the system is in these *)
let numbers () =
  let seed = ref 1 in
  fun least most ->
    seed := ((!seed * 1103515245) + 12345) land 0x3fffffff;
    least +. ((most -. least) *. float_of_int !seed /. 0x1p30)

let digest parts = Digest.to_hex (Digest.string (String.concat " " parts))
let bits x = Int64.to_string (Int64.bits_of_float x)
let equal what expected got = check_eq what ~show:Fun.id ~expected ~got

let%test_unit "sines" =
  let number = numbers () in
  let angles = List.init 73 (fun n -> float_of_int ((5 * n) - 180)) @ List.init 20_000 (fun _ -> number (-180.) 180.) in
  (* no farther than one step from what the system says *)
  let is_next x y = Float.abs (x -. y) <= Float.succ (Float.abs y) -. Float.abs y in
  let of_ degrees =
    let p = Globe.point degrees 0. and angle = degrees *. (Float.pi /. 180.) in
    if not (is_next p.x (cos angle) && is_next p.y (sin angle)) then fail (Printf.sprintf "of %h degrees" degrees);
    [ bits p.x; bits p.y ]
  in
  equal "all of them" "7d7c243995ddeeb4475c5c91f22862fd" (digest (List.concat_map of_ angles))

let%test_unit "the keys of places" =
  let number = numbers () in
  let on_earth () = (number (-180.) 180., number (-90.) 90.) in
  let near (x, y) = (Float.max (-180.) (Float.min 180. (x +. number (-2.) 2.)), Float.max (-90.) (Float.min 90. (y +. number (-2.) 2.))) in
  let pair (x, y) = Bson.(array [ float x; float y ]) in
  let shape kind coordinates = Bson.(doc [ ("type", str kind); ("coordinates", coordinates) ]) in
  let line () = let at = on_earth () in shape "LineString" (Bson.array (List.init 5 (fun _ -> pair (near at)))) in
  let triangle () = let at = on_earth () in let a = pair (near at) in shape "Polygon" Bson.(array [ array [ a; pair (near at); pair (near at); a ] ]) in
  let keys kind make n =
    let spec = Key.of_description Bson.(doc [ ("name", str "p"); ("key", doc [ ("p", str kind) ]) ]) in
    digest (List.concat (List.init n (fun _ -> (Key.entries spec (Bson.doc [ ("p", make ()) ])).keys)))
  in
  let point () = pair (on_earth ()) in
  equal "on the sphere" "2c464746ffb37f4fdbcd0937877cd782" (keys "2dsphere" point 20_000);
  equal "on the plane" "8684f629a509f21044a623092588a84c" (keys "2d" point 20_000);
  equal "of lines" "f9c3939c6b97926fc93060ca1ccdadc6" (keys "2dsphere" line 1000);
  equal "of polygons" "5194369c7bf467a51c19b78a24f28415" (keys "2dsphere" triangle 1000)

let%test_unit "a deviation" =
  let deviation = Fold.deviation ~sample:false () in
  List.iter (fun x -> deviation.add (Bson.float x)) [ 1.8; 6.1; -2.4; -2.9; -3.8 ];
  equal "of five numbers" "3.708692491970721" (Ejson.to_relaxed_string (deviation.result ()))
