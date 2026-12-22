open Refused
module Table = Fold.Table

let need spec what key = match Bson.get spec key with Some v -> v | None -> refuse 9 "%s needs '%s'" what key

(* in the order in which the groups first appear *)
let partitions key docs =
  let groups = Table.create 16 and order = ref [] in
  List.iter
    (fun doc ->
      let k = match key doc with v when v == Expr.missing -> Bson.Null | v -> v in
      match Table.find_opt groups k with
      | Some l -> l := doc :: !l
      | None ->
        let l = ref [ doc ] in
        Table.add groups k l;
        order := l :: !order)
    docs;
  List.rev_map (fun l -> List.rev !l) !order

let by_expression ?vars = function
  | None -> fun docs -> [ docs ]
  | Some e ->
    let e = Expr.compile ?vars e in
    partitions (Expr.run e)

let number v = match Bson.as_float v with Some f when v != Expr.missing -> Some f | _ -> None

(* the milliseconds or numbers that a range window or a derivative counts in *)
let scale (v : Bson.t) = match v with Date ms -> Some (Int64.to_float ms) | v -> number v

let unit_ms = function
  | None -> 1.
  | Some (Bson.String u) -> (
    match Calendar.unit_ u with
    | Week -> 604800000. | Day -> 86400000. | Hour -> 3600000. | Minute -> 60000. | Second -> 1000. | Millisecond -> 1.
    | _ -> refuse 5490704 "unit must be 'week' or smaller")
  | Some _ -> refuse 5490704 "'unit' must be a string"

type bound = Unbounded | Current | By of float

let bounds (v : Bson.t) =
  let bound = function
    | Bson.String "unbounded" -> Unbounded
    | String "current" -> Current
    | v -> ( match number v with Some f -> By f | None -> refuse 5339902 "Window bounds must be 'unbounded', 'current', or a number") in
  match v with Array [ a; b ] -> (bound a, bound b) | _ -> refuse 5339900 "Window bounds must be a 2-element array"

(* from the documents of a partition to the value of each *)
type output = Bson.t array -> Bson.t array

let value e doc = match Expr.run e doc with v when v == Expr.missing -> Bson.Null | v -> v

let accumulated ?vars ~sort spec window : output =
  let make = Accumulator.compile ?vars spec in
  let whole docs =
    let run = make () in
    Array.iter run.step docs;
    let v = run.result () in
    Array.map (fun _ -> v) docs
  in
  (* [first i] and [last i] never go back as [i] goes on *)
  let sliding docs first last =
    let n = Array.length docs in
    let run = ref (make ()) and from = ref 0 and upto = ref 0 in
    Array.init n (fun i ->
        let a = max 0 (first i) and b = min n (last i + 1) in
        if a > !from then (run := make (); from := a; upto := a);
        for j = !upto to b - 1 do !run.step docs.(j) done;
        upto := max !upto b;
        !run.result ())
  in
  match window with
  | None -> whole
  | Some w -> (
    match (Bson.get w "documents", Bson.get w "range") with
    | Some d, None -> (
      let shift = function
        | By f when Float.is_integer f -> int_of_float f
        | By _ -> refuse 5339902 "Numeric document-based bounds must be an integer"
        | _ -> 0
      in
      match bounds d with
      | Unbounded, Unbounded -> whole
      | a, b ->
        fun docs ->
          sliding docs
            (fun i -> if a = Unbounded then 0 else i + shift a)
            (fun i -> if b = Unbounded then Array.length docs - 1 else i + shift b))
    | None, Some r -> (
      let a, b = bounds r and unit_ = unit_ms (Bson.get w "unit") in
      let path = match sort with [ (name, 1) ] -> name | _ -> refuse 5339902 "Range-based bounds require sortBy a single field, ascending" in
      match (a, b) with
      | Unbounded, Unbounded -> whole
      | _ ->
        fun docs ->
          let at =
            Array.map
              (fun d ->
                match Option.bind (Path.get d path) scale with
                | Some f -> f
                | None -> refuse 5429413 "Invalid range: Expected the sortBy field to be a number or a date")
              docs
          in
          let n = Array.length docs in
          let by = function By f -> f *. unit_ | _ -> 0. in
          let lo = ref 0 and hi = ref (-1) in
          let first i = if a = Unbounded then 0 else (while !lo < n && at.(!lo) < at.(i) +. by a do incr lo done; !lo) in
          let last i = if b = Unbounded then n - 1 else (while !hi + 1 < n && at.(!hi + 1) <= at.(i) +. by b do incr hi done; !hi) in
          sliding docs first last)
    | None, None -> whole
    | _ -> refuse 5339901 "'window' takes either 'documents' or 'range'")

let ranked order f : output =
 fun docs ->
  let rank = ref 0 and dense = ref 0 in
  Array.mapi
    (fun i d ->
      if i = 0 || Sorter.compare order docs.(i - 1) d <> 0 then (rank := i + 1; incr dense);
      Bson.Int (f ~rank:!rank ~dense:!dense))
    docs

(* the documents where the value is a number, with where they are *)
let points ~sort e docs =
  let path = match sort with [ (name, _) ] -> name | _ -> refuse 605001 "a single sortBy field is needed" in
  Array.map (fun d -> match (Option.bind (Path.get d path) scale, number (value e d)) with Some x, Some y -> Some (x, y) | _ -> None) docs

(* null between two known values *)
let interpolate points i =
  match points.(i) with
  | Some (_, y) -> Some y
  | None -> None

let linear ~sort ?vars e : output =
  let e = Expr.compile ?vars e in
  fun docs ->
    let path = match sort with [ (name, _) ] -> name | _ -> refuse 605001 "$linearFill needs a single sortBy field" in
    let x i = Option.value ~default:0. (Option.bind (Path.get docs.(i) path) scale) in
    let known = points ~sort e docs in
    let n = Array.length docs in
    let next = Array.make (n + 1) n in
    for i = n - 1 downto 0 do next.(i) <- (if known.(i) <> None then i else next.(i + 1)) done;
    let before = ref (-1) in
    Array.init n (fun i ->
        match interpolate known i with
        | Some _ -> before := i; value e docs.(i)
        | None when !before < 0 || next.(i) = n -> Null
        | None ->
          let y j = snd (Option.get known.(j)) in
          let a = !before and b = next.(i) in
          Float (y a +. ((y b -. y a) *. (x i -. x a) /. (x b -. x a))))

let carried ?vars e : output =
  let e = Expr.compile ?vars e in
  fun docs ->
    let last = ref Bson.Null in
    Array.map (fun d -> (match value e d with Null -> () | v -> last := v); !last) docs

let function_ ?vars ~sort ~order (spec : Bson.t) : output =
  let fields = match spec with Document f -> f | _ -> refuse 9 "The output of $setWindowFields must be an object" in
  let window = List.assoc_opt "window" fields in
  let sorted name = if sort = [] then refuse 5371602 "%s must be specified with a sortBy" name in
  match List.remove_assoc "window" fields with
  | [ (("$rank" | "$denseRank" | "$documentNumber") as op, Document []) ] ->
    sorted op;
    if op = "$documentNumber" then Array.mapi (fun i _ -> Bson.Int (i + 1))
    else ranked order (fun ~rank ~dense -> if op = "$rank" then rank else dense)
  | [ ("$shift", arg) ] ->
    sorted "$shift";
    let e = Expr.compile ?vars (need arg "$shift" "output") in
    let by = match Num.to_int64 (need arg "$shift" "by") with Some n -> Int64.to_int n | None -> refuse 5371601 "$shift 'by' must be a whole number" in
    let default = match Bson.get arg "default" with Some d -> value (Expr.compile ?vars d) (Document []) | None -> Null in
    fun docs -> Array.mapi (fun i _ -> if i + by < 0 || i + by >= Array.length docs then default else value e docs.(i + by)) docs
  | [ ("$locf", e) ] -> carried ?vars e
  | [ ("$linearFill", e) ] -> linear ~sort ?vars e
  | [ ("$expMovingAvg", arg) ] ->
    sorted "$expMovingAvg";
    let e = Expr.compile ?vars (need arg "$expMovingAvg" "input") in
    let alpha =
      match (Option.bind (Bson.get arg "N") number, Option.bind (Bson.get arg "alpha") number) with
      | Some n, None when n > 0. -> 2. /. (n +. 1.)
      | None, Some a when a > 0. && a < 1. -> a
      | _ -> refuse 9 "$expMovingAvg needs either 'N' or 'alpha', between 0 and 1"
    in
    fun docs ->
      let mean = ref None in
      Array.map
        (fun d ->
          (match (number (value e d), !mean) with
           | Some x, None -> mean := Some x
           | Some x, Some m -> mean := Some ((x *. alpha) +. (m *. (1. -. alpha)))
           | None, _ -> ());
          match !mean with Some m -> Bson.Float m | None -> Null)
        docs
  | [ (("$derivative" | "$integral" | "$covariancePop" | "$covarianceSamp") as op, arg) ] ->
    let xy, scale =
      if String.starts_with ~prefix:"$cov" op then
        match arg with
        | Array [ x; y ] ->
          let x = Expr.compile ?vars x and y = Expr.compile ?vars y in
          ((fun docs -> Array.map (fun d -> match (number (value x d), number (value y d)) with Some x, Some y -> Some (x, y) | _ -> None) docs), 1.)
        | _ -> refuse 9 "%s takes two expressions" op
      else (sorted op; (points ~sort (Expr.compile ?vars (need arg op "input")), unit_ms (Bson.get arg "unit")))
    in
    let over l : Bson.t =
      let n = float_of_int (List.length l) in
      let area = List.fold_left ( +. ) 0. in
      match (op, l) with
      | "$derivative", (x, y) :: _ :: _ ->
        let x', y' = List.nth l (List.length l - 1) in
        if x' = x then Null else Float ((y' -. y) /. ((x' -. x) /. scale))
      | "$derivative", _ | _, [] -> Null
      | "$integral", l ->
        let rec go = function (x, y) :: ((x', y') :: _ as rest) -> ((x' -. x) /. scale *. (y +. y') /. 2.) :: go rest | _ -> [] in
        Float (area (go l))
      | _ ->
        let by = if op = "$covariancePop" then n else n -. 1. in
        let mean f = area (List.map f l) /. n in
        let mx = mean fst and my = mean snd in
        if by <= 0. then Null else Float (area (List.map (fun (x, y) -> (x -. mx) *. (y -. my)) l) /. by)
    in
    (* the window gathers places, the points are read once *)
    let places = accumulated ?vars ~sort (Document [ ("$push", String "$i") ]) in
    fun docs ->
      let points = xy docs in
      let marked = Array.mapi (fun i d -> Bson.Document (("i", Int i) :: List.remove_assoc "i" (Bson.fields d))) docs in
      Array.map
        (function
          | Bson.Array l -> over (List.filter_map (function Bson.Int i -> points.(i) | _ -> None) l)
          | _ -> Null)
        (places window marked)
  | [ field ] -> accumulated ?vars ~sort (Document [ field ]) window
  | _ -> refuse 9 "The output of $setWindowFields takes one function and a window"

let put outputs docs =
  let docs = Array.of_list docs in
  let made = List.map (fun (path, f) -> (path, f docs)) outputs in
  List.mapi
    (fun i doc ->
      List.fold_left (fun doc (path, values) -> Projection.apply (Projection.add_fields (Document [ (path, Document [ ("$literal", values.(i)) ]) ])) doc) doc made)
    (Array.to_list docs)

let sorting spec =
  match Bson.get spec "sortBy" with
  | None -> (Sorter.compile (Document []), [])
  | Some s ->
    let order = Sorter.compile s in
    (order, Sorter.fields order)

let fields ?vars spec =
  let order, sort = sorting spec in
  let split = by_expression ?vars (Bson.get spec "partitionBy") in
  let outputs = List.map (fun (path, f) -> (path, function_ ?vars ~sort ~order f)) (Bson.fields (need spec "$setWindowFields" "output")) in
  fun docs -> List.concat_map (fun docs -> put outputs (Sorter.sort order docs)) (split docs)

let by_fields spec =
  match Bson.get spec "partitionByFields" with
  | None | Some (Array []) -> fun docs -> [ docs ]
  | Some (Array names) ->
    let names = List.map (function Bson.String s -> s | _ -> refuse 14 "partitionByFields must be strings") names in
    partitions (fun d -> Array (List.map (fun n -> Option.value ~default:Bson.Null (Path.get d n)) names))
  | Some _ -> refuse 14 "partitionByFields must be an array"

let fill ?vars spec =
  let order, sort = sorting spec in
  let split =
    match Bson.get spec "partitionBy" with Some _ as e -> by_expression ?vars e | None -> by_fields spec
  in
  let outputs =
    List.map
      (fun (path, how) ->
        let old = Bson.String ("$" ^ path) in
        match (Bson.get how "value", Bson.get how "method") with
        | Some v, None ->
          let e = Expr.compile ?vars (Document [ ("$ifNull", Array [ old; v ]) ]) in
          (path, Array.map (value e))
        | None, Some (String "locf") -> (path, carried ?vars old)
        | None, Some (String "linear") -> (path, linear ~sort ?vars old)
        | _ -> refuse 6050202 "$fill takes a 'value' or a 'method', 'linear' or 'locf'")
      (Bson.fields (need spec "$fill" "output"))
  in
  fun docs -> List.concat_map (fun docs -> put outputs (Sorter.sort order docs)) (split docs)

let densify spec =
  let name = match need spec "$densify" "field" with String s -> s | _ -> refuse 14 "$densify 'field' must be a string" in
  let range = need spec "$densify" "range" in
  let step = match Num.to_int64 (need range "$densify" "step"), number (need range "$densify" "step") with
    | _, Some f when f <= 0. -> refuse 5733401 "$densify 'step' must be positive"
    | Some n, _ -> `Whole n
    | None, Some f -> `Real f
    | _ -> refuse 14 "$densify 'step' must be a number"
  in
  let unit_ = Option.map (function Bson.String u -> Calendar.unit_ u | _ -> refuse 14 "'unit' must be a string") (Bson.get range "unit") in
  let next (v : Bson.t) : Bson.t =
    match (v, unit_, step) with
    | Date ms, Some u, `Whole n -> Date (Calendar.add Calendar.utc u n ms)
    | Date _, _, _ -> refuse 5733402 "$densify over dates needs a 'unit' and a whole 'step'"
    | v, _, `Whole n -> Option.value ~default:v (Num.add v (Num.of_int64 n))
    | v, _, `Real f -> Option.value ~default:v (Num.add v (Float f))
  in
  let split = by_fields spec in
  let keep = match Bson.get spec "partitionByFields" with Some (Array l) -> List.filter_map (function Bson.String s -> Some s | _ -> None) l | _ -> [] in
  let order = Sorter.compile (Document [ (name, Int 1) ]) in
  let at doc = Path.get doc name in
  let ends all =
    let known = List.filter_map at all in
    match known with
    | [] -> None
    | v :: rest ->
      let pick better = List.fold_left (fun a b -> if better (Bson.compare b a) then b else a) v rest in
      Some (pick (fun c -> c < 0), pick (fun c -> c > 0))
  in
  fun docs ->
    let overall = ends docs in
    let one docs =
      let docs = Sorter.sort order docs in
      let limits =
        match need range "$densify" "bounds" with
        | String "full" -> Option.map (fun (a, b) -> (a, b, true)) overall
        | String "partition" -> Option.map (fun (a, b) -> (a, b, true)) (ends docs)
        | Array [ a; b ] -> Some (a, b, false)
        | _ -> refuse 5733402 "$densify 'bounds' must be 'full', 'partition' or two values"
      in
      match (limits, docs) with
      | None, _ | _, [] -> docs
      | Some (from, upto, inclusive), sample :: _ ->
        let base = List.filter_map (fun k -> Option.map (fun v -> (k, v)) (Path.get sample k)) keep in
        let made v = Projection.apply (Projection.add_fields (Document (List.map (fun (k, v) -> (k, Bson.Document [ ("$literal", v) ])) (base @ [ (name, v) ])))) (Document []) in
        let inside v = let c = Bson.compare v upto in c < 0 || (inclusive && c = 0) in
        let rec go v docs acc =
          match docs with
          | d :: rest when (match at d with None | Some Null -> true | Some x -> Bson.compare x v < 0 || not (inside v)) -> go v rest (d :: acc)
          | d :: rest when Bson.equal (Option.get (at d)) v -> same v d rest acc
          | _ when inside v -> go (next v) docs (made v :: acc)
          | _ -> List.rev_append acc docs
        and same v d docs acc =
          match docs with
          | e :: rest when Option.fold ~none:false ~some:(Bson.equal v) (at e) -> same v e rest (d :: acc)
          | _ -> go (next v) docs (d :: acc)
        in
        go from docs []
    in
    List.concat_map one (split docs)
