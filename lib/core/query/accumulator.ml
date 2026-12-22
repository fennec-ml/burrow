open Refused

type t = unit -> run
and run = { step : Bson.t -> unit; result : unit -> Bson.t }

let compile ?vars (spec : Bson.t) : t =
  let op, arg = match spec with Document [ (op, arg) ] -> (op, arg) | _ -> refuse 40234 "The field must be an accumulator object" in
  let simple fold =
    let e = Expr.compile ?vars arg in
    fun () ->
      let f : Fold.t = fold () in
      { step = (fun doc -> f.add (Expr.run e doc)); result = f.result }
  in
  let part key = match Bson.get arg key with Some v -> v | None -> refuse 5787906 "%s needs '%s'" op key in
  let n () =
    match Num.to_int64 (Expr.run (Expr.compile ?vars (part "n")) (Bson.Document [])) with
    | Some n when n > 0L && n < 0x40000000L -> Int64.to_int n
    | _ -> refuse 5787908 "'n' must be greater than 0"
  in
  let input make =
    let e = Expr.compile ?vars (part "input") and n = n () in
    fun () ->
      let f : Fold.t = make n () in
      { step = (fun doc -> f.add (Expr.run e doc)); result = f.result }
  in
  (* of the documents in an order *)
  let ranked ~first ~many : t =
    let order = Sorter.compile (part "sortBy") and e = Expr.compile ?vars (part "output") in
    let n = if many then n () else 1 in
    fun () ->
      let docs = ref [] in
      let result () =
        let all = List.rev !docs in
        let picked =
          if first then Sorter.sort ~limit:n order all
          else
            let sorted = Sorter.sort order all in
            let skip = List.length sorted - n in
            List.filteri (fun i _ -> i >= skip) sorted
        in
        match List.map (fun d -> match Expr.run e d with v when v == Expr.missing -> Bson.Null | v -> v) picked with
        | l when many -> Bson.Array l
        | v :: _ -> v
        | [] -> Null
      in
      { step = (fun doc -> docs := doc :: !docs); result }
  in
  match op with
  | "$sum" -> simple Fold.sum
  | "$avg" -> simple Fold.average
  | "$min" -> simple Fold.min
  | "$max" -> simple Fold.max
  | "$first" -> simple Fold.first
  | "$last" -> simple Fold.last
  | "$push" -> simple Fold.push
  | "$addToSet" -> simple Fold.add_to_set
  | "$mergeObjects" -> simple Fold.merge
  | "$stdDevPop" -> simple (Fold.deviation ~sample:false)
  | "$stdDevSamp" -> simple (Fold.deviation ~sample:true)
  | "$count" -> if arg <> Document [] then refuse 5155402 "$count takes no arguments, i.e. $count:{}" else simple Fold.count
  | "$firstN" -> input Fold.first_n
  | "$lastN" -> input Fold.last_n
  | "$minN" -> input Fold.min_n
  | "$maxN" -> input Fold.max_n
  | "$top" -> ranked ~first:true ~many:false
  | "$topN" -> ranked ~first:true ~many:true
  | "$bottom" -> ranked ~first:false ~many:false
  | "$bottomN" -> ranked ~first:false ~many:true
  | "$median" | "$percentile" ->
    let e = Expr.compile ?vars (part "input") in
    let gathered = Expr.compile ?vars (Document [ (op, Document (List.map (fun (k, v) -> if k = "input" then (k, Bson.String "$v") else (k, v)) (Bson.fields arg))) ]) in
    fun () ->
      let f = Fold.push () in
      { step = (fun doc -> f.add (Expr.run e doc)); result = (fun () -> Expr.run gathered (Document [ ("v", f.result ()) ])) }
  | _ -> refuse 15952 "unknown group operator '%s'" op
