(* In a program what is not OCaml has one name for all libraries, see lib/names.awk. *)

open Started

let stubs = Filename.concat (Sys.getcwd ()) "../../lib"
let libraries = Array.to_list (Sys.readdir stubs)

let given archive =
  let nm = Unix.open_process_args_in "nm" [| "nm"; "-g"; archive |] in
  let lines = In_channel.input_all nm |> String.split_on_char '\n' in
  if Unix.close_process_in nm <> Unix.WEXITED 0 then fail ("nm cannot read " ^ archive);
  let name line =
    match List.filter (( <> ) "") (String.split_on_char ' ' line) with
    | [ _; ("T" | "D" | "B" | "S" | "R" | "C"); name ] -> Some (if name.[0] = '_' then String.sub name 1 (String.length name - 1) else name)
    | _ -> None
  in
  List.filter_map name lines

let%test_unit "what is not OCaml says whose it is" =
  let archive library = Printf.sprintf "%s/%s/libburrow_%s_stubs.a" stubs library library in
  let all = List.concat_map (fun library -> given (archive library)) (List.filter (fun library -> Sys.file_exists (archive library)) libraries) in
  check "there are some" (List.mem "burrow_JS_NewObject" all && List.mem "burrow_mdb_env_open" all);
  match List.filter (fun name -> not (String.starts_with ~prefix:"burrow_" name)) all with
  | [] -> ()
  | others -> fail (String.concat " " others)
