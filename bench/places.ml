(* Places in towns, on Burrow and on a mongod: what is near, what is inside of a circle or of a border with thousands of corners, and
   which areas a point is in.

   places.exe 1000000                      with a mongod of its own, if one is installed
   places.exe 1000000 mongodb://localhost  with one that is there, whose database "places" is dropped *)

let places = if Array.length Sys.argv > 1 then int_of_string Sys.argv.(1) else 200_000
let areas = max 1 (places / 50)
let d = Bson.doc
let i = Bson.int
let s = Bson.str
let l = Bson.array
let f = Bson.float

(* ---- the country: each document is made from its number alone ---------------------------------------------------- *)

(* the [k]th number of the document [n], from 0 to 1, as if by chance *)
let some n k =
  let mixed n shift factor = (n lxor (n lsr shift)) * factor in
  let n = mixed (mixed ((n * 64) + k + 0x1e3779b97f4a7c15) 30 0x3f58476d1ce4e5b9) 27 0x14d049bb133111eb in
  float_of_int (n land 0xffffffffffff) /. float_of_int 0x1000000000000

let among n k many = int_of_float (some n k *. float many)

(* A few towns are large and many are small. Most of a town is close to its middle. *)
let towns = 2000
let town_of n = int_of_float (float towns *. (some n 1 ** 3.))
let middle town = (-10. +. (40. *. some town 60), 36. +. (24. *. some town 61))

let around (x, y) n ~wide =
  let far = wide *. (some n 2 ** 2.) and turn = 2. *. Float.pi *. some n 3 in
  (x +. (far *. cos turn), y +. (0.6 *. far *. sin turn))

let where n = around (middle (town_of n)) n ~wide:0.2
let pair (x, y) = l [ f x; f y ]
let point at = d [ ("type", s "Point"); ("coordinates", pair at) ]
let categories = 40
let category n = s (Printf.sprintf "category %02d" (among n 4 categories))
let words = [| "old"; "house"; "at"; "the"; "river"; "garden"; "with"; "music"; "and"; "cake"; "little"; "corner"; "north"; "green" |]
let text n k count = s (String.concat " " (List.init count (fun j -> words.(among n (k + j) (Array.length words)))))

let place n =
  d
    [ ("_id", i n); ("name", text n 10 3); ("category", category n); ("rating", i (among n 5 50)); ("place", point (where n)); ("about", text n 20 12);
      ("open", Bson.bool (some n 6 < 0.8)) ]

(* a border with so many corners, as wide as that in degrees *)
let border at ~corners ~wide =
  let corner k =
    let turn = 2. *. Float.pi *. float k /. float corners in
    let far = wide *. (1. +. (0.1 *. sin (17. *. turn)) +. (0.02 *. sin (211. *. turn))) in
    (fst at +. (far *. cos turn), snd at +. (0.6 *. far *. sin turn))
  in
  d [ ("type", s "Polygon"); ("coordinates", l [ l (List.init (corners + 1) (fun k -> pair (corner (k mod corners)))) ]) ]

let area n = d [ ("_id", i n); ("name", text n 10 2); ("area", border (where (n * 7)) ~corners:(20 + among n 7 60) ~wide:(0.005 +. (0.03 *. some n 8))) ]

let indexes =
  let sphere = s "2dsphere" in
  [ ("places", "place", [ ("place", sphere) ], false); ("places", "category", [ ("category", i 1); ("place", sphere) ], false);
    ("areas", "area", [ ("area", sphere) ], false) ]

(* ---- what is asked ------------------------------------------------------------------------------------------- *)

let kilometres km = km /. 6378.1
let near ?most at = d [ ("$near", d (("$geometry", point at) :: (match most with Some m -> [ ("$maxDistance", i m) ] | None -> []))) ]
let circle at ~km = d [ ("$geoWithin", d [ ("$centerSphere", l [ pair at; f (kilometres km) ]) ]) ]
let inside shape = d [ ("$geoWithin", d [ ("$geometry", shape) ]) ]

(* somewhere in a town, and that one's middle *)
let here n = where (n * 7919)
let town n = middle (town_of (n * 7919))

let queries : (string * int * (Burrow_db.t -> int -> unit)) list =
  let find ?skip ?limit c q db = ignore (Burrow_db.find (Burrow_db.collection db c) (Backend.query ~selector:(d q) ?skip ?limit ())) in
  let count c q db = ignore (Burrow_db.count (Burrow_db.collection db c) (d q)) in
  let aggregate c stages db = ignore (Burrow_db.aggregate (Burrow_db.collection db c) (List.map d stages)) in
  [ ("the nearest 20", 1000, fun db n -> find "places" [ ("place", near (here n)) ] ~limit:20 db);
    ("the nearest 20 within 1 km", 1000, fun db n -> find "places" [ ("place", near (here n) ~most:1000) ] ~limit:20 db);
    ("the nearest 20 of a category", 1000, fun db n -> find "places" [ ("category", category n); ("place", near (here n)) ] ~limit:20 db);
    ("the nearest 20 that are open", 1000, fun db n -> find "places" [ ("open", Bson.bool true); ("place", near (here n)) ] ~limit:20 db);
    ("the 20 behind the nearest 1000", 100, fun db n -> find "places" [ ("place", near (here n)) ] ~skip:1000 ~limit:20 db);
    ("$geoNear of a category, $limit 20", 1000,
     fun db n ->
       let near = [ ("near", point (here n)); ("key", s "place"); ("distanceField", s "far"); ("query", d [ ("category", category n) ]) ] in
       aggregate "places" [ [ ("$geoNear", d near) ]; [ ("$limit", i 20) ] ] db);
    ("all within 1 km", 100, fun db n -> find "places" [ ("place", circle (here n) ~km:1.) ] db);
    ("all within 5 km", 20, fun db n -> find "places" [ ("place", circle (here n) ~km:5.) ] db);
    ("count within 5 km", 100, fun db n -> count "places" [ ("place", circle (here n) ~km:5.) ] db);
    ("count within 200 km", 5, fun db n -> count "places" [ ("place", circle (here n) ~km:200.) ] db);
    ("all inside of 3000 corners", 10, fun db n -> find "places" [ ("place", inside (border (town n) ~corners:3000 ~wide:0.1)) ] db);
    ("count inside of 3000 corners", 10, fun db n -> count "places" [ ("place", inside (border (town n) ~corners:3000 ~wide:0.1)) ] db);
    ("one category there", 10,
     fun db n -> find "places" [ ("category", category n); ("place", inside (border (town n) ~corners:3000 ~wide:0.1)) ] db);
    ("the areas that a point is in", 1000, fun db n -> find "areas" [ ("area", d [ ("$geoIntersects", d [ ("$geometry", point (here n)) ]) ]) ] db) ]

let writes : (string * int * (Burrow_db.t -> int -> unit)) list =
  [ ("insert", 1000, fun db n -> ignore (Burrow_db.insert (Burrow_db.collection db "places") (place (places + n))));
    ("move one", 1000,
     fun db n ->
       let moved = d [ ("$set", d [ ("place", point (here n)) ]) ] in
       ignore (Burrow_db.update (Burrow_db.collection db "places") ~multi:false ~upsert:false (d [ ("_id", i (n * 31 mod places)) ]) moved)) ]

let measure (side : Sides.side) =
  let loaded = List.map (Sides.load side) [ ("places", place, places); ("areas", area, areas) ] in
  let built = List.map (Sides.index side) indexes in
  let size = side.size () in
  let asked = List.map (Sides.ask side ~runs:5) queries in
  (loaded @ built @ asked @ List.map (Sides.ask side ~runs:1) writes, size)

let () =
  let address = if Array.length Sys.argv > 2 then Some Sys.argv.(2) else None in
  Sides.table ~name:"places" ~title:(Printf.sprintf "%d places in %d towns, %d areas" places towns areas) ?address measure
