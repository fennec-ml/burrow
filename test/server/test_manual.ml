(* doc/mongodb.mld says of every command, stage and operator of MongoDB whether it is here. This asks for each of them. *)
open Support

let page = String.split_on_char '\n' (In_channel.with_open_bin "../../doc/mongodb.mld" In_channel.input_all)
let is_heading line = String.starts_with ~prefix:"{1 " line || String.starts_with ~prefix:"{2 " line

let below heading =
  let rec from = function [] -> fail ("no heading " ^ heading) | line :: rest -> if line = heading then rest else from rest in
  let rec to_next = function line :: rest when not (is_heading line) -> line :: to_next rest | _ -> [] in
  to_next (from page)

(* what is in brackets, if it can be a name *)
let names lines =
  let is_part = function 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '$' | '_' -> true | _ -> false in
  let name piece = match String.index_opt piece ']' with Some n when n > 1 && String.for_all is_part (String.sub piece 0 n) -> Some (String.sub piece 0 n) | _ -> None in
  List.concat_map (fun line -> List.filter_map name (List.tl (String.split_on_char '[' line))) lines

(* the first sentence of each item has the names, and the others say what else there is *)
let missing =
  let first text = match String.index_opt text '.' with Some n -> String.sub text 0 n | None -> text in
  let items = String.concat " " (below "{1 What is not here}") |> String.split_on_char '{' |> List.filter (String.starts_with ~prefix:"b ") in
  names (List.map first items)

let is_unknown code why =
  List.mem code [ 59; 168; 203; 15952; 31082; 31264; 31325; 40324 ]
  || List.exists (contains why) [ "unknown operator"; "unknown top level operator"; "Unknown modifier"; "Unrecognized window function"; "runs JavaScript" ]

let is_known run command = match run command with _ -> true | exception Query.Refused.Refused (code, why) -> not (is_unknown code why)

let find filter = [ ("find", s "c"); ("filter", d filter) ]
let aggregate stage = [ ("aggregate", s "c"); ("pipeline", l [ d [ stage ] ]); ("cursor", d []) ]
let in_query name = [ find [ ("a", d [ (name, i 1) ]) ]; find [ (name, i 1) ] ]
let in_update name = [ [ ("findAndModify", s "c"); ("update", d [ (name, d [ ("a", i 1) ]) ]) ] ]
let as_stage name = [ aggregate (name, d []) ]
let as_expression name = [ aggregate ("$project", d [ ("x", d [ (name, s "$a") ]) ]) ]
let in_group name = [ aggregate ("$group", d [ ("_id", Null); ("x", d [ (name, s "$a") ]) ]) ]
let in_window name = [ aggregate ("$setWindowFields", d [ ("sortBy", d [ ("a", i 1) ]); ("output", d [ ("x", d [ (name, s "$a") ]) ]) ]) ]

let%test_unit "what the page says is here, is" =
  with_client (fun _ run ->
      ignore (run [ ("insert", s "c"); ("documents", l [ d [ ("a", i 1) ] ]) ]);
      let all heading ~least ask =
        let known name = List.exists (is_known run) (ask name) in
        check (heading ^ " has names") (List.length (names (below heading)) >= least);
        check_eq heading ~expected:[] ~got:(List.filter (fun name -> not (known name)) (names (below heading)));
        check "one that nobody has is not" (not (known "$nope"))
      in
      all "{2 In a query}" ~least:34 in_query;
      all "{2 In an update}" ~least:15 (fun name -> if List.mem name [ "$each"; "$position"; "$slice"; "$sort" ] then in_update "$push" else in_update name);
      all "{2 Stages}" ~least:40 as_stage;
      all "{2 Expressions}" ~least:171 as_expression;
      all "{2 In [$group]}" ~least:24 in_group;
      all "{2 In [$setWindowFields]}" ~least:36 in_window)

let%test_unit "what it says is not, is refused" =
  with_server (fun server ->
      let run = Client.run (server.connect ()) ~db:"admin" in
      let ways name = if name.[0] = '$' then List.concat_map (fun ask -> ask name) [ in_query; as_stage; as_expression; in_group ] else [ [ (name, i 1) ] ] in
      check "it has names" (List.length missing > 30);
      check_eq "none is known" ~expected:[] ~got:(List.filter (fun name -> List.exists (is_known run) (ways name)) missing))

let%test_unit "all commands are on it" =
  let listed = names (below "{2 Commands}") in
  let is_here name = Commands.find name <> None || List.mem name Login.commands in
  let shell = [ "mongosh"; "countDocuments"; "watch" ] in
  check_eq "those that it names" ~expected:[] ~got:(List.filter (fun name -> not (is_here name || List.mem name shell)) listed);
  (* between two Burrows, and between mongorestore and a server *)
  let inner = [ "burrowOplog"; "_mergeAuthzCollections" ] in
  let unnamed (c : Commands.t) = not (List.mem c.name (listed @ missing @ inner)) in
  check_eq "and those that there are" ~expected:[] ~got:(List.filter_map (fun c -> if unnamed c then Some c.Commands.name else None) (Commands.all ()))
