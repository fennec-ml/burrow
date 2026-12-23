type what =
  | Logged_in
  | Login_failed
  | Denied of { command : string; db : string }
  | Slow of { command : string; db : string; seconds : float }
  | Failed of { command : string; db : string; error : exn }
  | Broken of exn

type t = { at : float; peer : string; user : string option; what : what }

let pp ppf t =
  Format.fprintf ppf "%s%s " t.peer (match t.user with Some u -> " " ^ u | None -> "");
  match t.what with
  | Logged_in -> Format.pp_print_string ppf "logged in"
  | Login_failed -> Format.pp_print_string ppf "failed to log in"
  | Denied { command; db } -> Format.fprintf ppf "may not %s in %s" command db
  | Slow { command; db; seconds } -> Format.fprintf ppf "%s in %s took %.0f ms" command db (seconds *. 1000.)
  | Failed { command; db; error } -> Format.fprintf ppf "%s in %s failed: %s" command db (Printexc.to_string error)
  | Broken e -> Format.fprintf ppf "connection ended: %s" (Printexc.to_string e)
