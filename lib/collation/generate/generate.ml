(* Writes the order that all languages have in common, and then what each of them does to it, as MongoDB has them:

     dune exec lib/collation/generate/generate.exe -- mongodb://localhost root > lib/collation/root_table.ml
     dune exec lib/collation/generate/generate.exe -- mongodb://localhost > lib/collation/languages_table.ml

   A MongoDB server is asked for them, for it shows the sort key of a text, and that has the weights of all its letters in it. What
   Burrow has for a text is compared with it, and what is not the same yet is written down. With names behind the address it does so for
   these languages alone. *)

let of_all = [ "@collation=search"; "@collation=emoji"; "@collation=eor" ]

let languages =
  "af am ar as az be bg bn bo bs bs_Cyrl ca chr cs cy da de de_AT dsb dz ee el en en_US en_US_POSIX eo es et fa fa_AF fi fil fo fr fr_CA ga gl gu ha haw he hi hr hsb hu \
   hy id ig is it ja ka kk kl km kn ko kok ky lb lkt ln lo lt lv mk ml mn mr ms mt my nb ne nl nn om or pa pl ps pt ro ru se si sk sl smn sq sr sr_Latn sv sw ta te th to \
   tr ug uk ur vi wae yi yo zh zh_Hant zu"

(* Languages leaves out four others. *)
let variants =
  "ar@collation=compat bn@collation=traditional de@collation=phonebook de_AT@collation=phonebook es@collation=traditional fi@collation=traditional ja@collation=unihan \
   kn@collation=traditional ko@collation=unihan ln@collation=phonetic si@collation=dictionary sv@collation=standard vi@collation=traditional zh@collation=standard \
   zh@collation=unihan zh_Hant@collation=pinyin zh_Hant@collation=standard zh_Hant@collation=unihan"

let words = String.split_on_char ' '

let write_languages server wanted =
  let root = Once.get Root.order in
  let known = ref [] in
  let is_wanted name = wanted = [] || List.mem name wanted in
  (* Some languages have the same order. The first one has it, and the others say so. *)
  let write ?(always = true) ?like base name =
    if is_wanted name then begin
      let from = Unix.gettimeofday () in
      let locale = if name.[0] = '@' then "en" ^ name else name in
      let t = Tailoring.learn server base locale in
      let settings = Server.settings server locale and said = Learning.said t in
      let own = (like, Order.moves t.order, said) in
      (match List.assoc_opt own !known with
      | Some other when said <> [] || Order.moves t.order <> [] -> print_string (Writing.same ~name ~settings ~like:(Some other))
      | _ when said = [] && not always -> ()
      | _ -> print_string (Writing.language base ~name ~settings ~like t));
      known := (own, name) :: !known;
      Printf.eprintf "%s: %d own, %.1f s\n%!" name (List.length said) (Unix.gettimeofday () -. from);
      Some t.order
    end
    else None
  in
  print_string "(* Written by generate.ml. MongoDB asks ICU, whose orders are Unicode's: see LICENSE. *)\n\nopen Settings\nopen Language\n\nlet all =\n  [\n";
  let search = List.hd (List.map (write root) of_all) in
  List.iter (fun name -> ignore (write root name)) (words languages @ words variants);
  Option.iter
    (fun search ->
      List.iter
        (fun name -> if name <> "bs" && name <> "de" then ignore (write ~always:false ~like:(List.hd of_all) search (name ^ List.hd of_all)))
        (words languages))
    search;
  print_string "  ]\n"

let () =
  Eio_main.run @@ fun _ ->
  Eio.Switch.run @@ fun sw ->
  let server = Server.Client.connect ~sw Sys.argv.(1) in
  (match List.tl (List.tl (Array.to_list Sys.argv)) with
   | [ "root" ] -> print_string (Packing.common (Common.learn server))
   | wanted -> write_languages server wanted);
  Server.finish server
