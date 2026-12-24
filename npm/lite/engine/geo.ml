(* The lite edition knows no places. *)

type t = { area : Area.t; holds : Bson.t -> bool; point : (float * float) option; vouched : bool }
type centre = { around : Area.t; radian : float; is_geojson : bool; min : float; max : float; at : float * float }

let places _ = Lite.without "places"
let within _ _ = Lite.without "places"
let intersects _ = Lite.without "places"
let centre ~all:_ _ = Lite.without "places"
let reach _ = Lite.without "places"
let nearest _ _ _ = Lite.without "places"
let is_in_range _ _ = false
let is_measured_on _ _ = false
