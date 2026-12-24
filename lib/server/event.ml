type what =
  | Came
  | Turned_away
  | Says of Bson.t
  | Logged_in
  | Login_failed
  | Denied of { command : string; db : string }
  | Slow of {
      command : string;
      db : string;
      seconds : float;
      asked : Bson.t;
      origin : Bson.t option;
      plan : string option;
      keys : int;
      documents : int;
      returned : int option;
      error : (int * string) option;
    }
  | Unfit of { ns : string; document : Bson.t; why : Bson.t; taken : bool }
  | Failed of { command : string; db : string; error : exn }
  | Broken of exn
  | Unusable of { db : string; why : string }
  | Configured of { first : bool; configuration : Bson.t }
  | Went

type t = { at : float; connection : int; peer : string; user : string option; what : what }

let pp ppf t =
  Format.fprintf ppf "%s%s " t.peer (match t.user with Some u -> " " ^ u | None -> "");
  match t.what with
  | Came -> Format.pp_print_string ppf "connected"
  | Turned_away -> Format.pp_print_string ppf "was turned away, for there are too many connections"
  | Says program -> Format.fprintf ppf "is %s" (Bson.to_string program)
  | Logged_in -> Format.pp_print_string ppf "logged in"
  | Login_failed -> Format.pp_print_string ppf "failed to log in"
  | Denied { command; db } -> Format.fprintf ppf "may not %s in %s" command db
  | Slow { command; db; seconds; plan; documents; _ } ->
    Format.fprintf ppf "%s in %s took %.0f ms" command db (seconds *. 1000.);
    Option.iter (fun plan -> Format.fprintf ppf " for %d documents (%s)" documents plan) plan
  | Unfit { ns; document; taken; _ } ->
    Format.fprintf ppf "%s into %s what does not fit there: %s" (if taken then "wrote" else "may not write") ns (Bson.to_string document)
  | Failed { command; db; error } -> Format.fprintf ppf "%s in %s failed: %s" command db (Printexc.to_string error)
  | Broken e -> Format.fprintf ppf "did not end as it should: %s" (Printexc.to_string e)
  | Unusable { why; _ } -> Format.pp_print_string ppf why
  | Configured { first; configuration } ->
    Format.fprintf ppf "%s the replica set %s" (if first then "began" else "changed") (Bson.to_string configuration)
  | Went -> Format.pp_print_string ppf "is gone"
