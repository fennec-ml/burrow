type action = Run | End_server | Show_help | Show_version
type t = { action : action; config : string option; given : (string * Bson.t) list }

exception Invalid_command of string

let wrong fmt = Printf.ksprintf (fun why -> Options.wrong "Error parsing command line: %s" why) fmt

let parameter text =
  match String.index_opt text '=' with
  | Some i -> ("setParameter." ^ String.sub text 0 i, Bson.String (String.sub text (i + 1) (String.length text - i - 1)))
  | None -> Options.wrong "Illegal option assignment: \"%s\"" text

let verbosity text =
  if not (String.for_all (( = ) 'v') text) then Options.wrong "The \"verbose\" option string cannot contain any characters other than \"v\"";
  ("systemLog.verbosity", Bson.Int (String.length text))

let after n text = String.sub text n (String.length text - n)
let begins prefix text = String.starts_with ~prefix text

let parse args =
  let action = ref Run and config = ref None and given = ref [] and seen = ref [] in
  let give one = given := one :: !given in
  let once name = if List.mem name !seen then wrong " Multiple occurrences of option \"--%s\"" name else seen := name :: !seen in
  let long arg rest =
    let name, attached = match String.index_opt arg '=' with Some i -> (String.sub arg 2 (i - 2), Some (after (i + 1) arg)) | None -> (after 2 arg, None) in
    (* what it is given, and what comes after that *)
    let value () =
      match (attached, rest) with
      | Some value, _ -> (value, rest)
      | None, value :: rest when not (begins "--" value) -> (value, rest)
      | None, _ -> wrong "the required argument for option '--%s' is missing" name
    in
    let alone one = if attached <> None then wrong "option '--%s' does not take any arguments" name else give one; rest in
    if name <> "setParameter" then once name;
    match (name, Options.short_for name, Options.by_name name) with
    | "setParameter", _, _ -> let text, rest = value () in give (parameter text); rest
    | "config", _, _ -> let file, rest = value () in config := Some file; rest
    | "verbose", _, _ -> give (verbosity (Option.value ~default:"v" attached)); rest
    | _, Some one, _ -> alone one
    | _, _, Some { key; kind = Flag; _ } -> alone (key, Bool true)
    | _, _, Some option ->
      let text, rest = value () in
      give (option.key, Options.value option ~shown:name text);
      rest
    | _, None, None -> wrong "unrecognised option '--%s'" name
  in
  let rec go = function
    | [] -> ()
    | ("-h" | "--help") :: rest -> action := Show_help; go rest
    | "--version" :: rest -> if !action <> Show_help then action := Show_version; go rest
    | "--shutdown" :: rest -> if !action = Run then action := End_server; go rest
    | "-f" :: rest -> go ("--config" :: rest)
    | arg :: rest when begins "-v" arg -> give (verbosity (after 1 arg)); go rest
    | arg :: rest when begins "-f" arg -> go ("--config" :: after 2 arg :: rest)
    | arg :: rest when begins "--" arg && arg <> "--" -> go (long arg rest)
    | arg :: _ when begins "-" arg -> wrong "unrecognised option '%s'" arg
    | arg :: _ -> raise (Invalid_command arg)
  in
  go args;
  { action = !action; config = !config; given = List.rev !given }

let%test_unit "the forms of an option" =
  let open Hunt_unit in
  let given args = (parse args).given in
  let same what args = check what (given args = [ ("net.port", Bson.Int 4000); ("storage.dbPath", String "/d") ]) in
  same "with a space" [ "--port"; "4000"; "--dbpath"; "/d" ];
  same "with =" [ "--port=4000"; "--dbpath=/d" ];
  check "-vvv" (given [ "-vvv" ] = [ ("systemLog.verbosity", Bson.Int 3) ]);
  check "--verbose" (given [ "--verbose" ] = [ ("systemLog.verbosity", Bson.Int 1) ]);
  check "--verbose=vv" (given [ "--verbose=vv" ] = [ ("systemLog.verbosity", Bson.Int 2) ]);
  check "-f" ((parse [ "-f"; "/etc/mongod.conf" ]).config = Some "/etc/mongod.conf");
  check "help before everything" ((parse [ "--version"; "--help"; "--shutdown" ]).action = Show_help)

let%test_unit "what is wrong with one" =
  let wrong expected args =
    Hunt_unit.check_raises expected (function Options.Wrong why | Invalid_command why -> Hunt_unit.contains why expected | _ -> false) (fun () -> parse args)
  in
  wrong "unrecognised option '--prot'" [ "--prot"; "1" ];
  wrong "the required argument for option '--port' is missing" [ "--port" ];
  wrong "the required argument for option '--dbpath' is missing" [ "--dbpath"; "--auth" ];
  wrong "Multiple occurrences of option \"--port\"" [ "--port"; "1"; "--port"; "2" ];
  wrong "option '--auth' does not take any arguments" [ "--auth=1" ];
  wrong "Error parsing option \"port\" as int" [ "--port"; "27017x" ];
  wrong "Illegal option assignment: \"ttl\"" [ "--setParameter"; "ttl" ];
  wrong "start" [ "start" ]
