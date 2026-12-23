(* What the image mongo makes of its environment, without a container around it. *)

let name = "MONGO_INITDB_ROOT_USERNAME"
let password = "MONGO_INITDB_ROOT_PASSWORD"

(* It is called as the scripts around that image do. From root it goes to another user, who need not see the directories of a test. *)
let serving ?(env = []) ?(command = [ "mongod" ]) dir f =
  if Unix.geteuid () = 0 then skip "is not for root";
  serving ~called:"docker-entrypoint.sh" ~env ~before:command [ "--dbpath"; dir ] f

let%test_unit "a first user, for whom everybody has to log in" =
  let dir = directory () in
  let env = [ (name, "root"); (password, "for this test") ] in
  serving ~env dir (fun _ port ->
      with_client port (fun ask -> refused 13 (fun () -> insert ask "shop" [ d [] ]));
      with_client port ~login:("root", "for this test") (fun ask -> is "it may do everything" (i 1) (get "n" (insert ask "shop" [ d [] ]))));
  serving ~env:[ (name, "root"); (password, "another one") ] dir (fun _ port ->
      refused 18 (fun () -> with_client port ~login:("root", "another one") ignore);
      with_client port ~login:("root", "for this test") (fun ask -> is "there is one first start only" (i 1) (count ask "shop")))

let%test_unit "from files, as secrets come" =
  let secret text =
    let path = Filename.concat (directory ()) "secret" in
    write path (text ^ "\n");
    path
  in
  let env = [ (name ^ "_FILE", secret "root"); (password ^ "_FILE", secret "for this test") ] in
  serving ~env ~command:[] (directory ()) (fun _ port -> with_client port ~login:("root", "for this test") (fun ask -> is "it is there" (i 0) (count ask "shop")))

let%test_unit "it listens to all, and lets everybody in, if nothing else is said" =
  serving (directory ()) (fun t port ->
      with_client port (fun ask -> is "everybody" (i 0) (count ask "shop"));
      says "all" "0.0.0.0" (said t))

let%test_unit "what is wrong with the environment" =
  let fails env why =
    let code, said = outcome ~env [ "container"; "mongod"; "--dbpath"; directory () ] in
    check_eq why ~expected:1 ~got:code;
    says "it says so" why said
  in
  fails [ (name, "root") ] "both must be specified for a user to be created";
  fails [ (name, "root"); (name ^ "_FILE", "/secret"); (password, "x") ] "are exclusive";
  fails [ (name ^ "_FILE", "/there/is/none"); (password, "x") ] "/there/is/none"

let%test_unit "another program in its place" =
  check_eq "as docker run IMAGE echo hello" ~expected:(0, "hello\n") ~got:(outcome [ "container"; "echo"; "hello" ]);
  check_eq "one that there is not" ~expected:127 ~got:(fst (outcome [ "container"; "there-is-no-such-program" ]))

let () = exit (run ())
