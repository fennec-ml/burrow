(* Documents to values of a type and back: dune exec --release --workspace release.workspace bench/types.exe *)

open Burrow_sift

module Line = struct
  type t = { item : string; count : int; [@min 1] price : float } [@@deriving model]
end

module Order = struct
  type t = {
    id : string;
    customer : string; [@non_empty] [@max_len 80]
    email : string; [@email]
    status : string; [@one_of [ "open"; "paid"; "sent" ]]
    at : int64;
    note : string option;
    tags : string list;
    lines : Line.t list;
    paid : bool;
    total : float;
  }
  [@@deriving model]
end

module Task = struct
  type t = { id : string; title : string; n : int; done_ : bool } [@@deriving model]
end

let an_order =
  { Order.id = "64b7f0c2a1b2c3d4e5f60718"; customer = "Ada Lovelace"; email = "ada@example.com"; status = "paid"; at = 1700000000000L;
    note = Some "by the door \"left\""; tags = [ "new"; "gift" ]; paid = true; total = 199.5;
    lines = List.init 4 (fun i -> { Line.item = "shoe " ^ string_of_int i; count = i + 1; price = 19.95 }) }

let a_task = { Task.id = "64b7f0c2a1b2c3d4e5f60718"; title = "write it down"; n = 3; done_ = false }

let time what f =
  let run n =
    let words = Gc.minor_words () and began = Unix.gettimeofday () in
    for _ = 1 to n do ignore (Sys.opaque_identity (f ())) done;
    let each total = total /. float_of_int n in
    (each ((Unix.gettimeofday () -. began) *. 1e9), each (Gc.minor_words () -. words))
  in
  let n = max 1 (int_of_float (3e7 /. fst (run 2000))) in
  let ns, words = List.nth (List.sort compare (List.init 9 (fun _ -> run n))) 4 in
  Printf.printf "%-26s %8.0f ns %7.0f words\n%!" what ns words

let all_of what codec v =
  let document = Sift.to_bson codec v and json = Sift.encode_json codec v in
  if Sift.decode codec document <> Ok v || Sift.decode_json codec json <> Ok v then failwith what;
  time (what ^ " decode") (fun () -> Sift.decode codec document);
  time (what ^ " to_bson") (fun () -> Sift.to_bson codec v);
  time (what ^ " encode_checked") (fun () -> Sift.encode_checked codec v);
  time (what ^ " encode_json") (fun () -> Sift.encode_json codec v);
  time (what ^ " decode_json") (fun () -> Sift.decode_json codec json)

let one what codec document = time what (fun () -> Sift.decode codec document)

let () =
  Gc.set { (Gc.get ()) with minor_heap_size = 1_048_576 };
  all_of "task" Task.codec a_task;
  all_of "order" Order.codec an_order;
  one "an email" Sift.(email string) (Bson.str an_order.email)
