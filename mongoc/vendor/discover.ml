(* The flags to compile and link against libmongoc, which build.sh has built if it was not there yet. *)

module C = Configurator.V1

let words s = List.filter (( <> ) "") (String.split_on_char ' ' (String.trim s))

let run c ?env prog args =
  let r = C.Process.run c ?env prog args in
  if r.exit_code <> 0 then C.die "%s failed:\n%s" prog r.stderr;
  r.stdout

let () =
  let build = ref "" in
  C.main ~args:[ ("-build", Arg.Set_string build, "the script that builds libmongoc") ] ~name:"burrow-mongoc" (fun c ->
      let prefix = String.trim (run c "sh" [ !build ]) in
      let env = [ "PKG_CONFIG_PATH=" ^ Filename.concat prefix "lib/pkgconfig" ^ ":" ^ Option.value ~default:"" (Sys.getenv_opt "PKG_CONFIG_PATH") ] in
      let pkg_config args = words (run c ~env "pkg-config" args) in
      let cflags = pkg_config [ "--cflags"; "mongoc2-static" ] in
      let libs = pkg_config [ "--libs"; "--static"; "mongoc2-static" ] in
      (* the .pc file misspells it, which a case-sensitive disk minds *)
      let libs = List.map (function "Corefoundation" -> "CoreFoundation" | flag -> flag) libs in
      C.Flags.write_sexp "c_flags.sexp" cflags;
      C.Flags.write_sexp "c_library_flags.sexp" libs)
