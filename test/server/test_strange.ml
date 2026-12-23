(* Commands of every kind in which one thing after the other is replaced by what does not belong there. Each is answered, and none
   finds a case that was not thought of, which would be told as an InternalError. *)

open Support
open Samples

(* every place in a document, with what is there replaced *)
let rec changed (v : Bson.t) with_ : Bson.t list =
  match v with
  | Document fields -> with_ :: List.concat (List.mapi (fun at (_, inner) -> List.map (fun v -> Bson.Document (List.mapi (fun i (n, old) -> (n, if i = at then v else old)) fields)) (changed inner with_)) fields)
  | Array items -> with_ :: List.concat (List.mapi (fun at inner -> List.map (fun v -> Bson.Array (List.mapi (fun i old -> if i = at then v else old) items)) (changed inner with_)) items)
  | _ -> [ with_ ]

let commands cmd = List.concat_map (fun v -> List.filter_map (function Bson.Document c when c <> [] -> Some c | _ -> None) (List.tl (changed (Document cmd) v))) strange

(* passwords are hashed, and written to the disk before that is said *)
let seconds = 120.

let ask_all ~db commands_ =
  with_server ~seconds (fun server ->
      let client = ref (server.connect ()) in
      let run ~db cmd = Client.ask !client ~db cmd in
      ignore (run ~db:"t" [ ("insert", s "c"); ("documents", l (List.init 6 (fun n -> d [ ("_id", i n); ("a", i n); ("b", i (n / 2)); ("t", s "x"); ("l", l [ i n ]) ]))) ]);
      ignore (run ~db:"t" [ ("createIndexes", s "c"); ("indexes", l [ d [ ("key", d [ ("a", i 1) ]); ("name", s "a_1") ] ]) ]);
      let wrong = ref [] in
      let one cmd =
        match run ~db cmd with
        | answer -> if Bson.get_int answer "code" = Some 1 then wrong := (Bson.to_string (Document cmd), Bson.to_string answer) :: !wrong
        | exception (End_of_file | Eio.Io _) -> client := server.connect ()
      in
      List.iter (fun cmd -> List.iter one (commands cmd)) commands_;
      ignore (Client.run (server.connect ()) ~db:"t" [ ("ping", i 1) ]);
      match !wrong with
      | [] -> ()
      | l ->
        let show (cmd, answer) = Printf.sprintf "\n  %s\n    %s" cmd answer in
        fail (Printf.sprintf "%d without an answer of its own:%s" (List.length l) (String.concat "" (List.map show (List.filteri (fun n _ -> n < 40) (List.rev l))))))

let%test_unit "reading" = ask_all ~db:"t" reading
let%test_unit "writing" = ask_all ~db:"t" writing
let%test_unit "of the server" = ask_all ~db:"admin" on_admin
let%test_unit "the others" = ask_all ~db:"t" others
let () = exit (run ())
