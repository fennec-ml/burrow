type durability = Full | Relaxed | No_sync

type endpoint = {
  host : string;
  port : int;
  login : (string * string) option;
  tls : (string * string) option;
  read_only : bool;
  replica_set : string option;
}

type t =
  | Memory
  | Burrow of { dir : string; db : string; endpoint : endpoint option; durability : durability }
  | Mongo of { uri : string; db : string }

let default_port = 27017
let default_db = "test"

let after prefix s =
  let n = String.length prefix in
  if String.starts_with ~prefix s then Some (String.sub s n (String.length s - n)) else None

(* "a:b" -> ("a", Some "b") *)
let cut c s =
  match String.index_opt s c with
  | Some i -> (String.sub s 0 i, Some (String.sub s (i + 1) (String.length s - i - 1)))
  | None -> (s, None)

let hex c =
  match c with
  | '0' .. '9' -> Some (Char.code c - 48)
  | 'a' .. 'f' -> Some (Char.code c - 87)
  | 'A' .. 'F' -> Some (Char.code c - 55)
  | _ -> None

let decode s =
  let b = Buffer.create (String.length s) and n = String.length s in
  let rec go i =
    if i < n then
      match if s.[i] = '%' && i + 2 < n then (hex s.[i + 1], hex s.[i + 2]) else (None, None) with
      | Some h, Some l ->
        Buffer.add_char b (Char.chr ((h * 16) + l));
        go (i + 3)
      | _ ->
        Buffer.add_char b s.[i];
        go (i + 1)
  in
  go 0;
  Buffer.contents b

let ( let* ) = Result.bind

let parse_port = function
  | None | Some "" -> Ok default_port
  | Some p -> (
    match int_of_string_opt p with
    | Some n when n >= 0 && n < 65536 -> Ok n
    | _ -> Error "a port is a number below 65536")

(* [::1]:27017, 127.0.0.1:27017, :27017 *)
let parse_host s =
  match after "[" s with
  | Some rest -> (
    match cut ']' rest with
    | host, Some port ->
      let* port = parse_port (after ":" port) in
      Ok (host, port)
    | _, None -> Error (Printf.sprintf "%S has no closing bracket" s))
  | None ->
    let host, port = cut ':' s in
    let* port = parse_port port in
    Ok ((if host = "" then "127.0.0.1" else host), port)

type params = { tls_ : bool; cert : string option; key : string option; read_only_ : bool; set : string option; sync : durability option }

let parse_params query =
  let sync params level =
    match params.sync with
    | Some other when other <> level -> Error "the address says twice what a write waits for, and not the same"
    | _ -> Ok { params with sync = Some level }
  in
  let flag name = function
    | None | Some "" | Some "1" | Some "true" -> Ok true
    | Some "0" | Some "false" -> Ok false
    | Some v -> Error (Printf.sprintf "%s is true or false, not %S" name v)
  in
  List.fold_left
    (fun acc param ->
      let* acc = acc in
      let name, value = cut '=' param in
      let value = Option.map decode value in
      match String.lowercase_ascii name with
      | "" -> Ok acc
      | "tls" -> Result.map (fun tls_ -> { acc with tls_ }) (flag name value)
      | "cert" -> Ok { acc with cert = value }
      | "key" -> Ok { acc with key = value }
      | "readonly" -> Result.map (fun read_only_ -> { acc with read_only_ }) (flag name value)
      | "replicaset" when Option.value ~default:"" value <> "" -> Ok { acc with set = value }
      | "replicaset" -> Error "replicaset is the name of one: replicaset=main"
      | "sync" -> (
        match value with
        | Some "full" -> sync acc Full
        | Some "relaxed" -> sync acc Relaxed
        | Some "none" -> sync acc No_sync
        | v -> Error (Printf.sprintf "sync is full, relaxed or none, not %S" (Option.value ~default:"" v)))
      | "nosync" -> Result.bind (flag name value) (fun yes -> if yes then sync acc No_sync else Ok acc)
      | other -> Error (Printf.sprintf "there is no option %S; the options are sync, nosync, readonly, replicaset, tls, cert and key" other))
    (Ok { tls_ = false; cert = None; key = None; read_only_ = false; set = None; sync = None })
    (String.split_on_char '&' query)

let parse_burrow rest =
  let rest, query = cut '?' rest in
  let authority, path =
    match String.index_opt rest '/' with
    | Some i -> (String.sub rest 0 i, String.sub rest i (String.length rest - i))
    | None -> (rest, "")
  in
  let* p = parse_params (Option.value query ~default:"") in
  let path = decode path in
  let db = Filename.basename path in
  let* () =
    if path = "" || db = "/" || db = "." then
      Error "a burrow:// address ends in an absolute path, the last part of it the database: burrow:///var/lib/app/main"
    else Ok ()
  in
  (* burrow://tmp/shop/main has a slash too few. As a host called tmp it would open a port, and look for the files in /shop. *)
  let is_plain = function 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '-' -> true | _ -> false in
  let* () =
    if authority <> "" && authority <> "localhost" && String.for_all is_plain authority then
      Error (Printf.sprintf "%S would be a host here. A path on this disk has a third slash: burrow:///%s. A host is named with its port" authority rest)
    else Ok ()
  in
  let* tls =
    match (p.cert, p.key) with
    | Some cert, Some key -> Ok (Some (cert, key))
    | None, None when not p.tls_ -> Ok None
    | _ -> Error "tls takes two files: ?tls&cert=/path/to/cert.pem&key=/path/to/key.pem"
  in
  let* endpoint =
    if authority = "" then
      if tls <> None || p.read_only_ || p.set <> None then
        Error "tls, readonly and replicaset are for the endpoint, and this address names no host and port"
      else Ok None
    else
      let login, host =
        match String.rindex_opt authority '@' with
        | Some i -> (Some (String.sub authority 0 i), String.sub authority (i + 1) (String.length authority - i - 1))
        | None -> (None, authority)
      in
      let* login =
        match Option.map (cut ':') login with
        | None -> Ok None
        | Some (user, Some password) when user <> "" -> Ok (Some (decode user, decode password))
        | Some _ -> Error "a login is a user and a password: burrow://user:password@host:port/path"
      in
      let* host, port = parse_host host in
      Ok (Some { host; port; login; tls; read_only = p.read_only_; replica_set = p.set })
  in
  Ok (Burrow { dir = Filename.dirname path; db; endpoint; durability = Option.value ~default:Full p.sync })

(* What the address of a MongoDB server can say, in small letters. [minpoolsize], [maxconnecting] and [maxidletimems] are for drivers that
   need the advice: ours has a connection when there is something to do, and tries one that has rested before it relies on it. *)
let mongo_options =
  [ "appname"; "authmechanism"; "authmechanismproperties"; "authsource"; "compressors"; "connecttimeoutms"; "directconnection";
    "heartbeatfrequencyms"; "journal"; "loadbalanced"; "localthresholdms"; "maxconnecting"; "maxidletimems"; "maxpoolsize"; "maxstalenessseconds";
    "minpoolsize"; "readconcernlevel"; "readpreference"; "readpreferencetags"; "replicaset"; "retryreads"; "retrywrites"; "servermonitoringmode";
    "serverselectiontimeoutms"; "serverselectiontryonce"; "sockettimeoutms"; "srvmaxhosts"; "srvservicename"; "ssl"; "tls";
    "tlsallowinvalidcertificates"; "tlsallowinvalidhostnames"; "tlscafile"; "tlscertificatekeyfile"; "tlscertificatekeyfilepassword";
    "tlsdisablecertificaterevocationcheck"; "tlsdisableocspendpointcheck"; "tlsinsecure"; "w"; "waitqueuetimeoutms"; "wtimeoutms";
    "zlibcompressionlevel" ]

let is_size = function Some v -> ( match int_of_string_opt v with Some n -> n >= 0 | None -> false) | None -> false

let mistake ~is_login option =
  let written, value = cut '=' option in
  let name = String.lowercase_ascii written in
  if option = "" then None
  else if not (List.mem name mongo_options) then
    if is_login || value = None then Some "what stands behind the ? of the address is no option of a MongoDB server's, or an @ of the password is not written as %40"
    else Some (Printf.sprintf "the address of a MongoDB server has no option %S" written)
  else if (name = "maxpoolsize" || String.ends_with ~suffix:"ms" name) && not (is_size value) then
    Some (Printf.sprintf "%s is a number, and not a negative one" name)
  else None

let parse_mongo uri rest =
  (* a login may have any sign but @ as it is *)
  let rest = match cut '@' rest with _, Some rest -> rest | rest, None -> rest in
  let hosts, options = cut '?' rest in
  let hosts, db = match cut '/' hosts with hosts, Some db when db <> "" -> (hosts, decode db) | hosts, _ -> (hosts, default_db) in
  let options = Option.value ~default:"" options in
  (* with another @ behind it, this is a piece of a password, which nobody is to read in a log *)
  let is_login = String.contains options '@' in
  if String.contains hosts '@' then Error "an @ of the user or the password is written as %40"
  else match List.find_map (mistake ~is_login) (String.split_on_char '&' options) with Some why -> Error why | None -> Ok (Mongo { uri; db })

let parse s =
  let s = String.trim s in
  match (after "burrow://" s, after "mongodb://" s, after "mongodb+srv://" s) with
  | Some rest, _, _ -> parse_burrow rest
  | _, Some rest, _ | _, _, Some rest -> parse_mongo s rest
  | None, None, None ->
    if s = ":memory:" then Ok Memory
    else Error "a database address is one like burrow:///var/lib/app/main, one that starts with mongodb://, or :memory:"
