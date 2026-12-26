(* Takes the examples out of the documentation, for the compiler to read and for a test to run.

   extract.exe examples PATH … [--open MODULES PATH …]   all of them as one file; those of the paths behind [--open] see these modules
   extract.exe program README.md                           the first one of them, which keeps nothing here
   extract.exe output README.md                            what is said there that it prints
   extract.exe ids                                         what comes in, without what is new each time *)

let read path = In_channel.with_open_bin path In_channel.input_all

let find part text from =
  let n = String.length part in
  let rec go i = if i + n > String.length text then None else if String.sub text i n = part then Some i else go (i + 1) in
  go from

(* where each begins, and what it is *)
let between opening closing path =
  let text = read path in
  let line at = 1 + String.fold_left (fun n c -> if c = '\n' then n + 1 else n) 0 (String.sub text 0 at) in
  let rec go from =
    match find opening text from with
    | None -> []
    | Some at ->
      let first = at + String.length opening in
      let last = Option.get (find closing text first) in
      (line first, String.sub text first (last - first)) :: go (last + String.length closing)
  in
  go 0

let of_ocaml path = if Filename.check_suffix path ".md" then between "```ocaml\n" "```" path else between "{[" "]}" path

(* A line of its own for each mistake, with the place where it is. Nothing of it is run. *)
let rec examples opened = function
  | "--open" :: modules :: rest -> examples (String.concat "" (List.map (( ^ ) " open ") (String.split_on_char ' ' modules))) rest
  (* what the compiler reads of an interface without its tests, once more *)
  | path :: rest when Filename.check_suffix path ".pp.mli" -> examples opened rest
  | path :: rest ->
    let print (line, example) = Printf.printf "let _ = fun () -> let module _ = struct open Names%s;;\n# %d %S\n%s\nend in ()\n\n" opened line path example in
    List.iter print (of_ocaml path);
    examples opened rest
  | [] -> ()

let replace part by text =
  match find part text 0 with
  | None -> failwith (part ^ " is not in it")
  | Some at ->
    let after = at + String.length part in
    String.sub text 0 at ^ by ^ String.sub text after (String.length text - after)

(* An id has 17 letters and digits. *)
let without_ids text =
  let is_one c = match c with 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' -> true | _ -> false in
  let words = Buffer.create 100 and word = Buffer.create 17 in
  let ends () =
    Buffer.add_string words (if Buffer.length word = 17 then "(an id)" else Buffer.contents word);
    Buffer.clear word
  in
  String.iter
    (fun c ->
      if is_one c then Buffer.add_char word c
      else (
        ends ();
        Buffer.add_char words c))
    text;
  ends ();
  Buffer.contents words

let () =
  match List.tl (Array.to_list Sys.argv) with
  | "examples" :: paths -> examples "" paths
  | [ "program"; path ] -> print_string (replace "burrow:///tmp/shop/main" ":memory:" (snd (List.hd (of_ocaml path))))
  | [ "output"; path ] -> print_string (without_ids (snd (List.hd (between "$ dune exec ./shop.exe\n" "```" path))))
  | [ "ids" ] -> print_string (without_ids (In_channel.input_all stdin))
  | _ -> exit 2
