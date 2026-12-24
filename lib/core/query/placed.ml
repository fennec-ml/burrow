(* A cell is eight bytes, which are a number as well. *)
let number key = Bson.Int64 (String.get_int64_be key 0)

let key_of n =
  let b = Bytes.create Cell.size in
  Bytes.set_int64_be b 0 n;
  Bytes.unsafe_to_string b

let encode : Bson.t -> string = function Int64 n -> key_of n | v -> Key_codec.encode v

(* What is at the end of a path, arrays as a whole. Behind an array a number leads to an element, and to no field of one. *)
let rec values (path : Path.t) (v : Bson.t) =
  let behind = function None -> [] | Some v -> ( match path.rest with None -> [ v ] | Some rest -> values rest v) in
  match v with
  | Document fields -> behind (Bson.field path.name fields)
  | Array elements when path.index >= 0 -> behind (List.nth_opt elements path.index)
  | Array elements -> List.concat_map (function Bson.Document _ as e -> values path e | _ -> []) elements
  | _ -> []

let is_container : Bson.t -> bool = function Document _ | Array _ -> true | _ -> false

(* ---- on the earth ----------------------------------------------------------------------------------- *)

(* the most cells for a line or a polygon *)
let few = 16

let cells : Geojson.t -> string list = function
  | At (x, y) when Globe.is_on x y -> [ Cell.point (Cell.of_point (Globe.point x y)) ]
  | At (x, y) -> raise (Geojson.No_place (Printf.sprintf "can't project geometry into spherical CRS: %s" (Message.value (Array [ Float x; Float y ]))))
  | Figures figures ->
    let key ((cell : Cell.t), inside) = if cell.level = Cell.deepest then Cell.area (Cell.above cell (cell.level - 1)) ~inside:false else Cell.area cell ~inside in
    List.sort_uniq String.compare (List.map key (Cover.cells Cell.sphere [ Area.round figures ] ~most:few))

(* The elements of an array can be places beside it, as they are for a selector. *)
let on_sphere name (v : Bson.t) =
  let place = Geojson.read ~name v in
  Option.iter (fun why -> raise (Geojson.No_place why)) (Geojson.flaw place);
  match v with
  | Array l when List.exists is_container l ->
    let sound (_, place) = if Geojson.flaw place = None then Some place else None in
    List.concat_map cells (place :: List.filter_map sound (List.concat_map Geo.places (List.filter is_container l)))
  | _ -> cells place

let given path doc = match List.sort_uniq Bson.compare (values path doc) with [ (Null | Array [] | Document []) ] -> [] | l -> l

let on_earth doc (path : Path.t) =
  let rec last (path : Path.t) = match path.rest with Some rest -> last rest | None -> path.name in
  try List.concat_map (on_sphere (last path)) (given path doc)
  with Geojson.No_place why -> Refused.refuse 16755 "Can't extract geo keys: %s  %s" (Message.value doc) why

(* ---- on a plane, where there are pairs and nothing else ----------------------------------------------- *)

let members : Bson.t -> Bson.t list = function Array l -> l | Document d -> List.map snd d | _ -> []

let on_plane (frame : Cell.frame) doc path =
  let refuse code format = Printf.ksprintf (fun why -> Refused.refuse code "%s :: caused by :: %s" why (Message.value doc)) format in
  let until = frame.from +. frame.width in
  let is_in x = x >= frame.from && x <= until in
  let pair v =
    match members v with
    | [] -> None
    | [ _ ] -> refuse 13068 "geo field only has 1 element"
    | x :: y :: _ -> (
      match (Bson.as_float x, Bson.as_float y) with
      | Some x, Some y when is_in x && is_in y -> Some (Cell.point (Cell.on_plane frame x y))
      | Some _, Some _ -> refuse 13027 "point not in interval of [ %g, %g ]" frame.from until
      | _ -> refuse 13026 "geo values must be 'legacy coordinate pairs' for 2d indexes")
  in
  let each v = if is_container v then pair v else Refused.refuse 16804 "location object expected, location array not in correct format" in
  let all v =
    match members v with
    | [] -> []
    | first :: _ when Num.is_number first -> [ pair v ]
    | l -> List.map each l
  in
  List.filter_map Fun.id (List.concat_map all (values path doc))

(* ---- together ---------------------------------------------------------------------------------------------- *)

let distinct l = match l with [ _ ] -> l | l -> List.sort_uniq Bson.compare l

(* An index on the earth has each element of an array, one on a plane the whole of it. *)
let others (frame : Cell.frame) doc path : Bson.t list =
  if frame.on_plane then match values path doc with [] -> [ Null ] | [ v ] -> [ v ] | l -> [ Array l ]
  else begin
    let found = ref [] in
    Path.keys path doc (fun v -> found := Option.value ~default:Bson.Null v :: !found);
    if !found = [] then [ Null ] else distinct !found
  end

let rec beside = function
  | [] -> [ [] ]
  | values :: rest -> let rest = beside rest in List.concat_map (fun v -> List.map (fun r -> v :: r) rest) values

let tuples (frame : Cell.frame) fields doc =
  let places path = if frame.on_plane then on_plane frame doc path else on_earth doc path in
  let found = List.map (fun (path, is_place) -> if is_place then Some (List.map number (places path)) else None) fields in
  if List.for_all (function None | Some [] -> true | Some _ -> false) found then []
  else
    let all (path, _) = function None -> others frame doc path | Some [] -> [ Bson.Null ] | Some cells -> distinct cells in
    beside (List.map2 all fields found)

let is_area : Bson.t -> bool = function Int64 n -> Cell.is_area (key_of n) | _ -> false

let arrays (frame : Cell.frame) fields tuples doc =
  let is_one i = match List.sort_uniq Bson.compare (List.map (fun l -> List.nth l i) tuples) with [ v ] -> not (is_area v) | _ -> false in
  (* an index on a plane has pairs that lie too deep in a value for a selector *)
  let is_seen path = (not frame.on_plane) || List.for_all (fun v -> Geo.places v <> []) (values path doc) in
  let of_field i (path, is_place) =
    let found = Path.arrays path doc in
    if is_place then found land (Path.last path - 1) lor if is_one i && is_seen path then 0 else Path.last path else found
  in
  let all = List.mapi of_field fields in
  if List.for_all (( = ) 0) all then [] else all
