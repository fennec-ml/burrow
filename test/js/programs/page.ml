(* what a page uses whose queries all come from typed functions *)
open Burrow_core
open Burrow_sift

type fox = { id : string; name : string; age : int; dens : string list }

let name = Sift.(req "name" string)
let age = Sift.(req "age" int)
let dens = Sift.(opt_list "dens" string)

let codec =
  Sift.(
    record (fun id name age dens -> { id; name; age; dens })
    |> field doc_id (fun f -> f.id)
    |> field name (fun f -> f.name)
    |> field age (fun f -> f.age)
    |> field dens (fun f -> f.dens)
    |> seal)

let () =
  let foxes = Minimongo.plain () in
  let say id = Minimongo.find_one foxes ~selector:(Filter.to_bson (Filter.eq Sift.doc_id id)) () |> Option.iter (fun d -> print_endline (Bson.to_string d)) in
  let where = Filter.(any [ all [ gte age 3; not_ (has dens "north") ]; in_ name [ "Ada"; "Bo" ] ]) in
  let sort = Sort.(to_bson (by [ desc age; asc name ])) in
  let cursor = Minimongo.find foxes ~selector:(Filter.to_bson where) ~sort ~limit:2 ~fields:(Bson.doc [ ("name", Bson.int 1) ]) () in
  let _ = Minimongo.observe_changes cursor ~added:(fun id _ -> print_endline ("+" ^ id)) ~removed:(fun id -> print_endline ("-" ^ id)) () in
  let add id name age dens = ignore (Minimongo.insert foxes (Sift.to_bson codec { id; name; age; dens })) in
  add "a" "Ada" 1 [];
  add "c" "Cy" 9 [ "south" ];
  add "d" "Di" 4 [ "north" ];
  add "e" "Eve" 5 [];
  let change = Update.(to_bson (all [ inc age 1; push dens "north" ])) in
  ignore (Minimongo.update foxes ~multi:true (Filter.to_bson (Filter.gt age 4)) change);
  say "c"
