(* scripts around the image mongo call the one with which it begins by its name *)
let () =
  let name = Filename.basename Sys.argv.(0) and args = List.tl (Array.to_list Sys.argv) in
  exit (Burrow_program.Program.main (if name = "docker-entrypoint.sh" then "container" :: args else args))
