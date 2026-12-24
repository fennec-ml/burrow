open Refused
open Options

(* a document and what it sorts by *)
type row = { doc : Bson.t; key : Bson.t list }

(* From the documents of a partition, in order, to the value of each. They are asked for from the first to the last. *)
type output = row array -> int -> Bson.t

(* What the functions are told about the order. One by no field is given as well. *)
type order = { sorter : Sorter.t; is_given : bool }

(* the only field, if there is just one, and which way it goes *)
let one_field { sorter; _ } = match Sorter.fields sorter with [ (name, direction) ] -> Some (Expr.compile (String ("$" ^ name)), direction) | _ -> None

(* ---- which documents are in the window ------------------------------------------------------------- *)

(* The current document is one of all that have its key: from 0 on or up to it a range has all of them. *)
type bound = Unbounded | Current | By of Bson.t
type window = Documents of bound * bound | Range of bound * bound * Calendar.unit_ option

let whole = Documents (Unbounded, Unbounded)
let offset = function Unbounded -> None | Current -> Some (Bson.Int 0) | By v -> Some v
let left_open = function Documents (low, _) | Range (low, _, _) -> low = Unbounded

let window_of ?vars spec =
  let o = read "'window'" [ "documents"; "range"; "unit" ] spec ~wrong:9 ~unknown:9 in
  let unit = Option.map Calendar.unit_ (string ~wrong:9 o "unit") in
  let bound what : Bson.t -> bound = function
    | String "unbounded" -> Unbounded
    | String "current" -> Current
    | String _ -> refuse 9 "Window bounds must be 'unbounded', 'current', or a number"
    | e ->
      let v = constant ?vars 9 e in
      if not (Num.is_number v) then refuse 9 "Window bounds must be 'unbounded', 'current', or a number";
      if (what = `Documents || unit <> None) && Num.to_int32 v = None then
        refuse 9 (if unit = None then "Numeric document-based bounds must be an integer" else "With 'unit', range-based bounds must be an integer");
      By v
  in
  let bounds what = function
    | [ low; high ] ->
      let low = bound what low and high = bound what high in
      (match (offset low, offset high) with
       | Some low, Some high when Bson.compare low high > 0 -> refuse 5339900 "Lower bound must not exceed upper bound"
       | _ -> ());
      (low, high)
    | _ -> refuse 9 "Window bounds must be a 2-element array"
  in
  match (list ~wrong:9 o "documents", list ~wrong:9 o "range") with
  | Some _, Some _ -> refuse 9 "Window bounds can specify either 'documents' or 'range', not both"
  | None, Some l -> let low, high = bounds `Range l in Range (low, high, unit)
  | _, None when unit <> None -> refuse 9 "Window bounds can only specify 'unit' with range-based bounds"
  | Some l, None -> let low, high = bounds `Documents l in Documents (low, high)
  | None, None -> whole

(* The window of each document: from this one up to, and without, that one. Neither goes back from one document to the next. *)
let edges window order : row array -> int -> int * int =
  match window with
  | Documents (Unbounded, Unbounded) -> fun docs _ -> (0, Array.length docs)
  | Documents (low, high) ->
    if not order.is_given then refuse 5339901 "Document-based bounds require a sortBy";
    let by ~unbounded bound = match offset bound with None -> unbounded | Some v -> Option.get (Num.to_int32 v) in
    let low = by ~unbounded:(min_int / 2) low and high = by ~unbounded:(max_int / 2) high in
    fun docs ->
      let n = Array.length docs in
      let within i = Int.max 0 (Int.min n i) in
      let low = Int.max (-n) (Int.min n low) and high = Int.max (-n) (Int.min n high) in
      fun i -> (within (i + low), within (i + high + 1))
  | Range (low, high, unit) ->
    let field =
      match one_field order with
      | Some (field, 1) -> field
      | Some _ -> refuse 8947401 "Range-based bounds require an ascending sortBy"
      | None -> refuse 5339902 "Range-based bounds require sortBy a single field"
    in
    let check (key : Bson.t) =
      match (unit, key) with
      | Some _, Date _ -> ()
      | Some _, _ -> refuse 5429513 "Invalid range: Expected the sortBy field to be a date"
      | None, Date _ -> refuse 5429413 "Invalid range: For windows that involve dates, a unit must be given"
      | None, _ -> if not (Num.is_number key) then refuse 5429414 "Invalid range: Expected the sortBy field to be a number"
    in
    let shift (key : Bson.t) by =
      match (unit, key) with
      | Some unit, Date ms -> Bson.Date (Calendar.add Calendar.utc unit (Option.get (Num.to_int64 by)) ms)
      | _ -> Num.plus key by
    in
    fun docs ->
      let n = Array.length docs in
      let keys = Array.map (fun row -> Expr.run field row.doc) docs in
      let from = ref 0 and upto = ref 0 in
      let rec pass at test = if at < n && (check keys.(at); test keys.(at)) then pass (at + 1) test else at in
      fun i ->
        check keys.(i);
        (match low with
         | Unbounded -> ()
         | Current -> from := i
         | By v -> let bound = shift keys.(i) v in from := pass !from (fun key -> Bson.compare key bound < 0));
        (match high with
         | Unbounded -> upto := n
         | Current -> upto := i + 1
         | By v -> let bound = shift keys.(i) v in upto := pass !upto (fun key -> Bson.compare key bound <= 0));
        (!from, Int.max !from !upto)

(* ---- what gathers over it ------------------------------------------------------------------------------ *)

let over window order ~take start : output =
  let edges = edges window order and moves = not (left_open window) in
  fun docs ->
    let edges = edges docs and gathered : Slide.t = start () in
    (* so that what leaves again is not computed twice *)
    let taken = Array.make (if moves then Array.length docs else 0) Bson.Null in
    let from = ref 0 and upto = ref 0 and value = ref Bson.Null in
    fun i ->
      let low, high = edges i in
      if i = 0 || low > !from || high > !upto then begin
        for j = Int.max low !upto to high - 1 do
          let v = take docs.(j).doc in
          if moves then taken.(j) <- v;
          gathered.add v
        done;
        if moves then for j = !from to Int.min low !upto - 1 do gathered.remove taken.(j) done;
        from := low;
        upto := Int.max high !upto;
        value := gathered.result ()
      end;
      !value

(* What nothing leaves is gathered as in a group: the running totals of the other windows are not quite the same. *)
let gathering window fold slide = if left_open window then Slide.of_fold fold else (ignore (slide () : Slide.t); slide)

let accumulated ?vars op arg window order : output =
  let a = Accumulator.compile ?vars ~window:true op arg in
  over window order ~take:a.take (gathering window (fun () -> a.make (Document [])) a.slide)

(* The value of the first document in the window, or of the last. The others are not asked for theirs. *)
let end_of ?vars op arg window order : output =
  let e = Expr.compile ?vars arg and edges = edges window order in
  fun docs ->
    let edges = edges docs in
    fun i ->
      let low, high = edges i in
      if low >= high then Null else Fold.or_null (Expr.run e docs.(if op = "$first" then low else high - 1).doc)

(* the two values of a point or a pair *)
let two a b = fun doc -> Bson.Array [ Expr.run a doc; Expr.run b doc ]

let covariance ?vars op (arg : Bson.t) window order =
  let sample = op = "$covarianceSamp" in
  let take = match arg with Array [ x; y ] -> two (Expr.compile ?vars x) (Expr.compile ?vars y) | _ -> Expr.run (Expr.compile ?vars arg) in
  over window order ~take (Slide.covariance ~sample)

let milliseconds unit : Bson.t =
  match Calendar.unit_ unit with
  | Week -> Int 604800000 | Day -> Int 86400000 | Hour -> Int 3600000 | Minute -> Int 60000 | Second -> Int 1000 | Millisecond -> Int 1
  | _ -> refuse 5490710 "unit must be 'week' or smaller"

let curve ?vars op arg window order =
  let o = read op [ "input"; "unit" ] arg ~wrong:9 ~unknown:9 in
  let input = Expr.compile ?vars (need ~missing:9 any o "input") and unit = Option.map milliseconds (string ~wrong:9 o "unit") in
  let x = match one_field order with Some (field, _) -> field | None -> refuse 9 "%s requires a non-compound sortBy" op in
  let window =
    match window with
    | Some window -> window
    | None -> if op = "$derivative" then refuse 9 "$derivative requires explicit window bounds" else whole
  in
  over window order ~take:(two x input) (if op = "$derivative" then Slide.derivative ~unit else Slide.integral ~unit)

(* Where a value lies between the least and the greatest of the window. *)
let min_max_scaler ?vars arg window order : output =
  let o = read "$minMaxScaler" [ "input"; "min"; "max" ] arg in
  let input = Expr.compile ?vars (need any o "input") in
  let low, high =
    match (any o "min", any o "max") with
    | None, None -> (Bson.Int 0, Bson.Int 1)
    | Some low, Some high -> (constant ?vars 9 low, constant ?vars 9 high)
    | _ -> refuse 9 "$minMaxScaler needs neither or both of 'min' and 'max'"
  in
  if not (Num.is_number low && Num.is_number high) then refuse 9 "'min' and 'max' must be numbers, as arguments to $minMaxScaler";
  if Bson.compare low high >= 0 then refuse 9 "the 'max' must be strictly greater than 'min', as arguments to $minMaxScaler";
  let edges = edges window order in
  let low_, high_ = match window with Documents (low, high) | Range (low, high, _) -> (offset low, offset high) in
  let is_beyond sign = function Some v -> sign * Bson.compare v (Int 0) > 0 | None -> false in
  if is_beyond 1 low_ || is_beyond (-1) high_ then refuse 9 "The window of $minMaxScaler must contain the current document";
  let needs_number code = refuse code "'input' argument to $minMaxScaler must evaluate to a number" in
  let wrong = match window with Documents (Unbounded, _) -> 10487001 | Range (Unbounded, _, _) -> 10487004 | _ -> 10487000 in
  let own doc = let v = Expr.run input doc in if Num.is_number v then v else needs_number wrong in
  (* where documents leave the window again, nothing is no mistake before it is the document's own *)
  let moving doc = match Expr.run input doc with v when Fold.nothing v -> Bson.Null | v -> if Num.is_number v then v else needs_number 9522903 in
  let end_ fold slide = over window order ~take:(if left_open window then own else moving) (gathering window fold slide) in
  let least = end_ (Fold.min ?collation:None) (Slide.min ?collation:None) and greatest = end_ (Fold.max ?collation:None) (Slide.max ?collation:None) in
  fun docs ->
    let least = least docs and greatest = greatest docs and edges = edges docs in
    fun i ->
      ignore (edges i : int * int);
      let v = own docs.(i).doc in
      let least = least i and greatest = greatest i in
      if Bson.compare least greatest = 0 then low else Num.(plus (times (over (minus v least) (minus greatest least)) (minus high low)) low)

(* ---- what does not take a window ------------------------------------------------------------------------- *)

let ranked op arg order : output =
  if arg <> Bson.Document [] then refuse 5371603 "%s must be specified with '{}' as the value" op;
  if one_field order = None then refuse 5371602 "%s must be specified with a top level sortBy expression with exactly one element" op;
  fun docs ->
    let rank = ref 0 and dense = ref 0 in
    fun i ->
      if i = 0 || Sorter.compare_keys order.sorter docs.(i - 1).key docs.(i).key <> 0 then begin
        rank := i + 1;
        incr dense
      end;
      Int (match op with "$rank" -> !rank | "$denseRank" -> !dense | _ -> i + 1)

let shift ?vars arg order : output =
  let o = read "$shift" [ "output"; "by"; "default" ] arg ~wrong:9 ~unknown:9 in
  let value = Expr.compile ?vars (need ~missing:9 any o "output") in
  let by = need ~missing:9 any o "by" in
  let by = match Num.to_int32 by with Some n -> n | None -> refuse 9 "'$shift:by' field must be an integer, but found  by: %s" (Bson.to_string by) in
  let default = Option.fold ~none:Bson.Null ~some:(constant ?vars 9) (any o "default") in
  if not order.is_given then refuse 9 "'$shift' requires a sortBy";
  fun docs i ->
    let from = i + by in
    let v = if from >= 0 && from < Array.length docs then Expr.run value docs.(from).doc else Fold.missing in
    if v == Fold.missing then default else v

(* In decimals, whatever the numbers are: only what is given out is a double again. *)
let moving_average ?vars arg order : output =
  let o = read "$expMovingAvg" [ "input"; "N"; "alpha" ] arg ~wrong:9 ~unknown:9 in
  let input = Expr.compile ?vars (need ~missing:9 any o "input") in
  let one = Decimal.of_int64 1L in
  let alpha =
    match (any o "N", any o "alpha") with
    | Some v, None ->
      let n =
        match (Num.to_int64 v, Bson.as_float v) with
        | Some n, _ -> n
        | None, Some f when Float.is_nan f -> 0L
        | None, Some f when Float.abs f >= 0x1p63 -> if f > 0. then Int64.max_int else Int64.min_int
        | _ -> refuse 9 "'N' field must be an integer, but found  N: %s. To use a non-integer, use the 'alpha' argument instead" (Bson.to_string v)
      in
      if Int64.compare n 0L <= 0 then refuse 9 "'N' must be greater than zero. Got %Ld" n;
      Decimal.(div (of_int64 2L) (add (of_int64 n) one))
    | None, Some v ->
      if not (Num.is_number v && Bson.compare v (Int 0) > 0 && Bson.compare v (Int 1) < 0) then refuse 9 "'alpha' must be between 0 and 1 (exclusive)";
      Num.to_decimal v
    | _ -> refuse 9 "$expMovingAvg sub object must have exactly two fields: An 'input' field, and either an 'N' field or an 'alpha' field"
  in
  let rest = Decimal.(add one (neg alpha)) in
  if not order.is_given then refuse 9 "$expMovingAvg requires an explicit 'sortBy'";
  fun docs ->
    let mean = ref None and decimals = ref false in
    fun i ->
      let v = Expr.run input docs.(i).doc in
      if Num.is_number v then begin
        let x = Num.to_decimal v in
        mean := Some (match !mean with None -> x | Some mean -> Decimal.(add (mul x alpha) (mul mean rest)));
        match v with Decimal128 _ -> decimals := true | _ -> ()
      end;
      match !mean with
      | None -> Null
      | Some mean -> if !decimals then Num.of_decimal mean else Float (Decimal.to_float mean)

let carried ?vars arg : output =
  let e = Expr.compile ?vars arg in
  fun docs ->
    let last = ref Bson.Null in
    fun i ->
      let v = Expr.run e docs.(i).doc in
      if not (Fold.nothing v) then last := v;
      !last

(* on the line between the known values before and behind it *)
let interpolated ?vars arg order : output =
  let x =
    match one_field order with
    | Some (x, _) -> x
    | None -> refuse 605001 "$linearFill must be specified with a top level sortBy expression with exactly one element"
  in
  let e = Expr.compile ?vars arg in
  fun docs ->
    let x_of i =
      match Expr.run x docs.(i).doc with
      | Date _ as v -> v
      | v -> if Num.is_number v then v else refuse 14 "Value of the sortBy field must be numeric or a date"
    in
    let x i : Bson.t =
      let v = x_of i in
      if i > 0 then begin
        let last = x_of (i - 1) in
        if Bson.type_rank last <> Bson.type_rank v then refuse 14 "Conflicting sort value types";
        if Bson.compare last v = 0 then refuse 6050106 "There can be no repeated values in the sort field in the same partition"
      end;
      match v with Date ms -> Int64 ms | v -> v
    in
    let y i =
      match Expr.run e docs.(i).doc with
      | v when Fold.nothing v -> None
      | v -> if Num.is_number v then Some v else refuse 14 "Value to be filled must be numeric or nullish"
    in
    let rec next i = if i = Array.length docs then None else match y i with Some y -> Some (i, x i, y) | None -> next (i + 1) in
    let before = ref None and behind = ref None in
    fun i ->
      let x = x i in
      match (y i, !before) with
      | Some y, _ -> before := Some (x, y); y
      | None, None -> Null
      | None, Some (x1, y1) -> (
        (match !behind with Some (j, _, _) when j > i -> () | _ -> behind := next i);
        match !behind with None -> Null | Some (_, x2, y2) -> Num.(plus y1 (times (over (minus y2 y1) (minus x2 x1)) (minus x x1))))

(* ---- the stages --------------------------------------------------------------------------------------------- *)

let function_ ?vars order (name, (spec : Bson.t)) : output =
  let fields = match spec with Document fields -> fields | _ -> refuse 9 "The field '%s' must be an object" name in
  let op, arg, window =
    match List.partition (fun (key, _) -> String.starts_with ~prefix:"$" key) fields with
    | [ (op, arg) ], [] -> (op, arg, None)
    | (("$rank" | "$denseRank" | "$documentNumber"), _) :: _, _ -> refuse 5371601 "Rank style window functions take no other arguments"
    | [ (op, arg) ], [ ("window", spec) ] -> (op, arg, Some (window_of ?vars spec))
    | _ -> refuse 9 "The output '%s' must be one window function, beside its 'window'" name
  in
  let without f = if window = None then f else refuse 9 "'window' field is not allowed in %s" op in
  let in_window f = f (Option.value ~default:whole window) order in
  match op with
  | "$rank" | "$denseRank" | "$documentNumber" -> ranked op arg order
  | "$shift" -> without (shift ?vars arg order)
  | "$expMovingAvg" -> without (moving_average ?vars arg order)
  | "$locf" -> without (carried ?vars arg)
  | "$linearFill" -> without (interpolated ?vars arg order)
  | "$derivative" | "$integral" -> curve ?vars op arg window order
  | "$first" | "$last" -> in_window (end_of ?vars op arg)
  | "$covariancePop" | "$covarianceSamp" -> in_window (covariance ?vars op arg)
  | "$minMaxScaler" -> in_window (min_max_scaler ?vars arg)
  | _ -> in_window (accumulated ?vars op arg)

(* what the documents are given at these paths, as [$addFields] gives it *)
let put paths =
  let cells = List.mapi (fun i path -> (path, ("v" ^ string_of_int i, ref Bson.Null))) paths in
  let spec = Bson.Document (List.map (fun (path, (name, _)) -> (path, Bson.String ("$$" ^ name))) cells) in
  let t = Projection.add_fields ~stage:"$setWindowFields" ~vars:(Vars.make (List.map snd cells)) spec in
  fun doc values ->
    List.iter2 (fun (_, (_, cell)) v -> cell := v) cells values;
    Projection.apply t doc

(* one that is or leads to another; in this order the two are neighbours *)
let check_paths paths =
  let rec leads_to a b = match (a, b) with x :: a, y :: b -> String.equal x y && leads_to a b | rest, _ -> rest = [] in
  let rec go = function
    | a :: (b :: _ as rest) ->
      if leads_to a b then refuse 6307900 "$setWindowFields 'output' specification contains two conflicting paths";
      go rest
    | _ -> ()
  in
  go (Pace.sort (List.compare String.compare) (List.map Path.names paths))

(* the partition of a document, unless there is only one *)
let partition ~(vars : Vars.t) by =
  let check : Bson.t -> Bson.t = function
    | Array _ -> refuse 14 "An expression used to partition cannot evaluate to value of type array"
    | key -> Fold.or_null key
  in
  match by with
  | None -> None
  | Some e when Expr.fields e = Some [] && (not (mentions vars e)) && is_the_same e -> ignore (check (constant ~vars 14 e)); None
  | Some e -> let e = Expr.compile ~vars e in Some (fun doc -> check (Expr.run e doc))

let set_fields ?(vars = Vars.none) spec : Flow.stage =
  let o = read "$setWindowFields" [ "partitionBy"; "sortBy"; "output" ] spec ~wrong:9 in
  let output = Bson.fields (need document o "output") and partition = partition ~vars (any o "partitionBy") in
  let sort_by = document o "sortBy" in
  let sorter = Sorter.compile ~alone:(partition = None) ~vars (Option.value ~default:(Bson.Document []) sort_by) in
  let functions = List.map (function_ ~vars { sorter; is_given = sort_by <> None }) output in
  let paths = List.map fst output in
  check_paths paths;
  let put = put paths in
  let in_order = Best.sort ~prefix:(fun row -> Sorter.prefix sorter row.key) (fun a b -> Sorter.compare_keys sorter a.key b.key) in
  let computed (_, rows) =
    let rows = List.rev !rows in
    let rows = Array.of_list (if Sorter.fields sorter = [] then rows else in_order rows) in
    let values = List.map (fun f -> f rows) functions in
    Seq.init (Array.length rows) (fun i -> put rows.(i).doc (List.map (fun value -> value i) values))
  in
  Flow.gather (fun () ->
      let partitions = Fold.Table.create 16 in
      let add doc =
        let row = { doc; key = Sorter.key sorter doc } and by = match partition with None -> Bson.Null | Some partition -> Collation.value vars.collation (partition doc) in
        match Fold.Table.find_opt partitions by with Some rows -> rows := row :: !rows | None -> Fold.Table.add partitions by (ref [ row ])
      in
      let result () =
        let in_order = List.sort (fun (a, _) (b, _) -> Bson.compare a b) (Fold.Table.fold (fun by rows all -> (by, rows) :: all) partitions []) in
        Seq.concat_map computed (List.to_seq in_order)
      in
      { add; result })

let fill ?vars spec =
  let o = read "$fill" [ "partitionBy"; "partitionByFields"; "sortBy"; "output" ] spec ~wrong:9 in
  let output = Bson.fields (need document o "output") in
  if output = [] then refuse 6050203 "The output field in '$fill' must contain an object with at least one element";
  let by : Bson.t option =
    let fields = list o "partitionByFields" in
    match any o "partitionBy" with
    | Some (String _ | Document _) when fields <> None -> refuse 6050204 "Maximum one of 'partitionBy' and 'partitionByFields' can be specified in '$fill'"
    | Some (String _ | Document _) as by -> by
    | Some _ -> refuse 14 "$fill: 'partitionBy' must be an object or a string"
    | None -> ( match paths o "partitionByFields" with [] -> None | paths -> Some (at_paths paths))
  in
  let filled (path, how) =
    let old = Bson.String ("$" ^ path) in
    let o = match how with Bson.Document _ -> read "$fill" [ "value"; "method" ] how | _ -> refuse 6050200 "Each fill output specification must be an object with exactly one field" in
    match (any o "value", string o "method") with
    | Some _, Some _ -> refuse 6050201 "Each fill output specification must have exactly one of 'method' or 'value' fields, not both"
    | Some value, None -> Some (Either.Right (path, Bson.doc [ ("$ifNull", Bson.array [ old; value ]) ]))
    | None, Some "locf" -> Some (Left (path, Bson.doc [ ("$locf", old) ]))
    | None, Some "linear" -> Some (Left (path, Bson.doc [ ("$linearFill", old) ]))
    | None, Some _ -> refuse 6050202 "Method must be either locf or linear"
    | None, None -> None
  in
  let methods, values = List.partition_map Fun.id (List.filter_map filled output) in
  let given name = Option.fold ~none:[] ~some:(fun v -> [ (name, v) ]) in
  let windows = Bson.doc (given "partitionBy" by @ given "sortBy" (document o "sortBy") @ [ ("output", Bson.doc methods) ]) in
  (* what it is told of partitions and the order has to be right, also if no method needs it *)
  if methods = [] then begin
    (match by with Some (String path) when not (String.starts_with ~prefix:"$" path) -> refuse 16873 "FieldPath '%s' doesn't start with $" path | _ -> ());
    ignore (set_fields ?vars windows : Flow.stage)
  end;
  (if methods = [] then [] else [ ("$setWindowFields", windows) ]) @ if values = [] then [] else [ ("$addFields", Bson.doc values) ]
