open Query

type entry = { language : Language.t; order : Order.t Once.t }

let entries =
  Once.make (fun () ->
      let all = Hashtbl.create 256 in
      let add (language : Language.t) =
        let base = match language.like with None -> Root.order | Some name -> (Hashtbl.find all name).order in
        Hashtbl.replace all language.name { language; order = Once.make (fun () -> Language.order ~base:(Once.get base) language) }
      in
      List.iter add Languages_table.all;
      all)

let names () = List.sort compare (Hashtbl.fold (fun name _ names -> name :: names) (Once.get entries) [])

(* ---- by name ------------------------------------------------------------------- *)

let known name = Hashtbl.find_opt (Once.get entries) name

(* the language, and what stands behind it: "@collation=phonebook" *)
let apart name = match String.index_opt name '@' with None -> (name, "") | Some i -> (String.sub name 0 i, String.sub name i (String.length name - i))

(* An order for searching has other rules in some languages, and these two have none. *)
let for_all language variant = variant = "@collation=emoji" || variant = "@collation=eor" || (variant = "@collation=search" && not (List.mem language [ "bs"; "de" ]))

(* Hardly anybody asks for these. Each of the first three would be as large as the usual order of the Chinese, and in the last one a letter
   is another one behind itself, which no other order needs. *)
let left_out language variant =
  match language with
  | "zh" | "zh_Hant" -> List.mem variant [ "@collation=big5han"; "@collation=gb2312han"; "@collation=zhuyin" ]
  | "ko" -> variant = "@collation=searchjl"
  | _ -> false

(* as languages, scripts and regions are written: "EN-us" is en_US *)
let spelled name =
  let part i s = match String.length s with _ when i = 0 -> String.lowercase_ascii s | 4 -> String.capitalize_ascii (String.lowercase_ascii s) | _ -> String.uppercase_ascii s in
  List.mapi part (String.split_on_char '_' (String.map (function '-' -> '_' | c -> c) name))

let meant name =
  let rec longest parts =
    if parts = [] then None
    else
      let name = String.concat "_" parts in
      if known name <> None then Some name else longest (List.filteri (fun i _ -> i < List.length parts - 1) parts)
  in
  longest (spelled (fst (apart name)))

let find name =
  let language, variant = apart name in
  match known name with None when known language <> None && for_all language variant -> known variant | found -> found

let usual name =
  match find name with
  | Some { language; _ } -> Ok language.usual
  | None ->
    let language, variant = apart name in
    if left_out language variant then Refused.refuse 72 "Burrow does not have the order %s" name else Error (meant name)

(* ---- collations ---------------------------------------------------------------- *)

(* The last ones that were asked for, since each query names its collation again. *)
let made : (Settings.t * Collation.t) list Atomic.t = Atomic.make []
let most = 32

let make (settings : Settings.t) =
  match List.assoc_opt settings (Atomic.get made) with
  | Some collation -> collation
  | None ->
    let collation = Sort_key.collation (Once.get (Option.get (find settings.locale)).order) settings in
    Atomic.set made ((settings, collation) :: List.filteri (fun i _ -> i < most - 1) (Atomic.get made));
    collation

let collation ~of_collection spec = Option.map make (Settings.of_bson ~usual (if of_collection then Settings.completed spec else spec))
let install () = Collation.languages := collation
