(* The program as others start it, who know nothing of it but what it prints, how it answers and how it ends. *)

include Hunt_unit
module Client = Burrow_server.Client

let d = Bson.doc
let i = Bson.int
let s = Bson.str
let refused n f = check_raises (Printf.sprintf "refused with %d" n) (function Query.Refused.Refused (m, _) -> m = n | _ -> false) f

let get path v =
  Option.value ~default:Bson.Null (List.fold_left (fun v name -> Option.bind v (fun v -> Bson.get v name)) (Some v) (String.split_on_char '.' path))

let is what expected got = check_eq what ~show:Bson.to_string ~equal:Bson.equal ~expected ~got
let contains part text = Text.contains text part
let says what part text = check (Printf.sprintf "%s: %S is in %S" what part text) (contains part text)

(* ---- files ------------------------------------------------------------------------------------------ *)

let rec remove path =
  if Sys.is_directory path then begin
    Array.iter (fun f -> remove (Filename.concat path f)) (Sys.readdir path);
    Unix.rmdir path
  end
  else Sys.remove path

let directory () =
  let dir = Filename.temp_dir "burrow" "" in
  at_exit (fun () -> if Sys.file_exists dir then remove dir);
  dir

let read path = In_channel.with_open_bin path In_channel.input_all
let write path text = Out_channel.with_open_bin path (fun out -> output_string out text)

(* ---- the program --------------------------------------------------------------------------------------- *)

type t = { pid : int; said : string; mutable code : int option }

let program = Filename.concat (Sys.getcwd ()) "../../bin/main.exe"

(* what gives a program a terminal, with other arguments on each system *)
let script = "/usr/bin/script"
let on_terminal args = if Sys.file_exists "/proc" then [ "-qec"; Filename.quote_command program args; "/dev/null" ] else "-q" :: "/dev/null" :: program :: args

(** @param files how many it may have open, connections among them
    @param terminal somebody reads what it says *)
let start ?(called = "burrow") ?(env = []) ?files ?(terminal = false) args =
  let said = Filename.concat (directory ()) "said" in
  let output = Unix.openfile said [ O_CREAT; O_WRONLY; O_APPEND; O_CLOEXEC ] 0o600 and nothing = Unix.openfile "/dev/null" [ O_RDONLY; O_CLOEXEC ] 0 in
  let set = List.map (fun (name, value) -> name ^ "=" ^ value) env in
  let program, args =
    match files with
    | None when terminal -> (script, "script" :: on_terminal args)
    | None -> (program, called :: args)
    | Some n -> ("/bin/sh", "sh" :: "-c" :: Printf.sprintf "ulimit -n %d && exec \"$0\" \"$@\"" n :: program :: args)
  in
  let pid = Unix.create_process_env program (Array.of_list args) (Array.append (Array.of_list set) (Unix.environment ())) nothing output output in
  List.iter Unix.close [ output; nothing ];
  { pid; said; code = None }

let said t = read t.said

let ended t =
  if t.code = None then begin
    match Unix.waitpid [ WNOHANG ] t.pid with
    | 0, _ -> ()
    | _, WEXITED code -> t.code <- Some code
    | _, (WSIGNALED _ | WSTOPPED _) -> t.code <- Some (-1)
  end;
  t.code <> None

(* a busy machine can take a minute to start a program *)
let patience = 120.

let rec until ?(limit = Unix.gettimeofday () +. patience) t what found =
  match found () with
  | Some v -> v
  | None when Unix.gettimeofday () > limit -> failwith (Printf.sprintf "it takes too long until %s: %s" what (said t))
  | None -> Unix.sleepf 0.003; until ~limit t what found

let code t = until t "it ends" (fun () -> if ended t then t.code else None)
let signal t s = if not (ended t) then Unix.kill t.pid s

(** One that ends by itself: its exit code and what it has said. *)
let outcome ?called ?env args =
  let t = start ?called ?env args in
  let code = code t in
  (code, said t)

(* ---- its log --------------------------------------------------------------------------------------------- *)

let entries text =
  let entry line = if String.starts_with ~prefix:"{\"t\"" line then Ejson.of_string_opt line else None in
  List.filter_map entry (String.split_on_char '\n' text)

let logged text id = List.find_opt (fun entry -> Bson.get entry "id" = Some (Bson.Int id)) (entries text)

let await_line ?log t id =
  (* it may just be on its way to another name *)
  let text () = match log with Some file -> ( try read file with Sys_error _ -> "") | None -> said t in
  until t (Printf.sprintf "the log has a line %d" id) (fun () ->
      let text = text () in
      match logged text id with Some _ -> Some text | None when ended t -> failwith ("it has ended: " ^ text) | None -> None)

(* For its first start a container has another server before this one. *)
let port ?log t =
  let waiting entry = if Bson.get entry "id" = Some (Bson.Int 23016) then Some (get "attr.port" entry) else None in
  match List.rev (List.filter_map waiting (entries (await_line ?log t 8423403))) with Int port :: _ -> port | _ -> failwith "no port"

(* ---- a server, and who talks to it -------------------------------------------------------------------------- *)

(* opam builds packages where no program may listen, on macOS at least *)
let may_listen () =
  let socket = Unix.socket ~cloexec:true PF_INET SOCK_STREAM 0 in
  Fun.protect ~finally:(fun () -> Unix.close socket) (fun () ->
      match Unix.bind socket (ADDR_INET (Unix.inet_addr_loopback, 0)); Unix.listen socket 1 with () -> true | exception Unix.Unix_error _ -> false)

let need_ports () = if Sys.getenv_opt "OPAM_PACKAGE_NAME" <> None && not (may_listen ()) then skip "needs a port"

(** It has a port that the system chooses, and no socket in the file system. *)
let serving ?called ?env ?files ?(before = []) args f =
  need_ports ();
  let t = start ?called ?env ?files (before @ [ "--port"; "0"; "--nounixsocket" ] @ args) in
  Fun.protect ~finally:(fun () -> signal t Sys.sigkill; ignore (code t)) (fun () -> f t (port t))

let ends_well t =
  signal t Sys.sigterm;
  check_eq "it ends well" ~expected:0 ~got:(code t)

let with_client ?tls ?login port f =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let client = Client.connect ~sw ~net:(Eio.Stdenv.net env) ?tls ?login (`Tcp (Eio.Net.Ipaddr.V4.loopback, port)) in
  f (fun db command -> Client.run client ~db command)

let insert ask ?(concern = []) db docs =
  ask db ([ ("insert", s "c"); ("documents", Bson.array docs) ] @ if concern = [] then [] else [ ("writeConcern", d concern) ])

let count ask db = get "n" (ask db [ ("count", s "c") ])
