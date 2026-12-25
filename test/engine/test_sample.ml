(* A $sample of a large collection finds a few by chance without a look at the others. *)
open Support

let sample n = d [ ("$sample", d [ ("size", i n) ]) ]
let ids docs = List.map (fun doc -> Option.get (Bson.get_int doc "_id")) docs

(* pages that hold many documents beside those that hold few *)
let many = 6000
let padded n = d [ ("_id", i n); ("group", i (n mod 3)); ("padding", s (String.make (if n < many / 2 then 10 else 900) 'x')) ]

let%test_unit "each as likely as any other, none twice, and nobody looks at the rest" =
  with_docs (List.init many padded) (fun db c ->
      let times = Array.make 10 0 and rounds = 200 and size = 100 in
      let early = ref 0 in
      for _ = 1 to rounds do
        let effort = Effort.make () in
        let found = ids (Engine.aggregate db ~effort c [ sample size ]) in
        check_eq "so many" ~show:string_of_int ~expected:size ~got:(List.length found);
        check_eq "each of them once" ~show:string_of_int ~expected:size ~got:(List.length (List.sort_uniq Int.compare found));
        check_eq "looked at" ~show:string_of_int ~expected:size ~got:(Effort.documents effort);
        if List.hd found < many / 2 then incr early;
        List.iter (fun n -> let part = n * 10 / many in times.(part) <- times.(part) + 1) found
      done;
      (* 2000 of each tenth, give or take 42: seven times that is not to be seen in a lifetime, and 100 more are for how full pages are *)
      Array.iteri (fun part n -> check (Printf.sprintf "of the tenth no. %d there are %d" part n) (abs (n - (rounds * size / 10)) < 400)) times;
      check (Printf.sprintf "in no order: %d times it begins with an early one" !early) (!early > 50 && !early < 150))

let%test_unit "what comes behind it, before it, and what is not there" =
  with_docs (List.init many padded) (fun db c ->
      let count ?(front = []) ?(behind = []) n = List.length (Engine.aggregate db c (front @ [ sample n ] @ behind)) in
      let is what expected got = check_eq what ~show:string_of_int ~expected ~got in
      let matching n = d [ ("$match", d [ ("group", i n) ]) ] in
      is "all, and no more than there are" many (count (2 * many));
      is "most of them" (many - 1) (count (many - 1));
      is "of those that match" 50 (count ~front:[ matching 1 ] 50);
      List.iter (fun doc -> is "one that matches" 1 (Option.get (Bson.get_int doc "group"))) (Engine.aggregate db c [ matching 1; sample 50 ]);
      is "sorted behind it" 30 (count ~behind:[ d [ ("$sort", d [ ("_id", up) ]) ]; d [ ("$limit", i 30) ] ] 50);
      is "counted" 1 (count ~behind:[ d [ ("$count", s "n") ] ] 50);
      List.iter
        (fun doc -> check "how it was drawn is beside it" (match Bson.get doc "by" with Some (Float f) -> f >= 0. && f <= 1. | _ -> false))
        (Engine.aggregate db c [ sample 5; d [ ("$project", d [ ("by", d [ ("$meta", s "randVal") ]) ]) ] ]);
      is "of what is not there" 0 (List.length (Engine.aggregate db (Engine.collection db "nothing") [ sample 5 ])))

let%test_unit "it sees what its transaction has written, and nothing that is gone" =
  with_docs (List.init many padded) (fun db c ->
      let tx = Engine.begin_txn db in
      ignore (Engine.remove db ~tx ~multi:true c (d [ ("_id", d [ ("$gte", i 1000) ]) ]));
      for _ = 1 to 20 do
        let found = ids (Engine.aggregate db ~tx c [ sample 40 ]) in
        check_eq "so many" ~show:string_of_int ~expected:40 ~got:(List.length found);
        check "only what is left" (List.for_all (fun n -> n < 1000) found)
      done;
      Engine.abort_txn db tx)
