(* What the npm package has instead of OCaml's printf writes the same, with all conversions that Burrow uses. It takes the text of a format, and nothing there
   says what has to follow. *)

let same format ours theirs =
  if not (String.equal ours theirs) then begin
    Stdlib.Printf.eprintf "%s: %S, and not %S\n" (string_of_format format) ours theirs;
    exit 1
  end

let each formats values =
  let one f v = let ours : _ -> string = Printf.sprintf (string_of_format f) in same f (ours v) (Stdlib.Printf.sprintf f v) in
  List.iter (fun f -> List.iter (one f) values) formats

let () =
  each [ "%d"; "a %d b"; "%i"; "%u"; "%x"; "%#x"; "%2d"; "%-5d|"; "%02d"; "%04x"; "%06x"; "%%%d%%" ] [ 0; 1; -1; 7; 42; -300; 65536; 0x3fffffff ];
  each [ "%Ld"; "%Lu"; "%Lx"; "%08Lx"; "%LdZ" ] [ 0L; -1L; 1772600767089L; Int64.max_int; Int64.min_int ];
  let floats = [ 0.; -0.; 1.; 0.1; -2.5; 1e21; 1e-7; 123456789.125; max_float; min_float; infinity; neg_infinity; nan ] in
  each [ "%g"; "%f"; "%e"; "%.0f"; "%.3f"; "%.15e"; "%.17g"; "%.59e" ] floats;
  let digits f n =
    let ours : string -> int -> float -> string = Printf.sprintf in
    same "%.*g" (ours "%.*g" n f) (Stdlib.Printf.sprintf "%.*g" n f);
    same "<%.*e>" (ours "<%.*e>" n f) (Stdlib.Printf.sprintf "<%.*e>" n f)
  in
  List.iter (fun f -> List.iter (digits f) [ 1; 6; 17 ]) floats;
  each [ "%s"; "%S"; "(%s)" ] [ ""; "a"; "it's \"ö\"\n\000" ];
  each [ "%c" ] [ 'a'; '\n'; '\255' ];
  let said = Buffer.create 8 in
  let into : int -> string -> unit = Printf.bprintf said "%d-%s" in
  into 1 "x";
  let over : char -> int -> unit = Printf.ksprintf (Buffer.add_string said) "%c%d" in
  over 'y' 2;
  same "%d-%s%c%d" (Buffer.contents said) "1-xy2";
  let nothing : string = Printf.sprintf "100%%, and no more" in
  same "%%" nothing "100%, and no more"
