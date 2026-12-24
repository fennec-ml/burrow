let wrong fmt = Printf.ksprintf (fun why -> raise (Settings.Refused (140, why))) fmt

let read ?(hint = "") what decode file =
  match In_channel.with_open_bin file In_channel.input_all with
  | exception Sys_error why -> wrong "cannot read the %s: %s" what why
  | text -> ( match decode text with Ok v -> v | Error (`Msg why) -> wrong "%s has no %s in PEM that Burrow can read: %s%s" file what why hint)

let both file =
  let read what decode = read ~hint:". The certificate and its private key belong into this one file" what decode file in
  (read "certificate" X509.Certificate.decode_pem_multiple, read "private key" X509.Private_key.decode_pem)

(* Where a certificate names no hosts, [mongosh] goes by its common name. Not every version of X509 does, so it is read here: behind the number of this field
   there are the kind of text, how long it is, and the text. *)
let common_name certificate =
  let subject = X509.Distinguished_name.encode_der (X509.Certificate.subject certificate) and field = "\x06\x03\x55\x04\x03" in
  let is_there k = String.sub subject k (String.length field) = field in
  let in_a_host = function 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '.' -> true | _ -> false in
  match List.find_opt is_there (List.init (max 0 (String.length subject - String.length field - 1)) Fun.id) with
  | None -> None
  | Some k ->
    let text = k + String.length field + 2 in
    let size = min (Char.code subject.[text - 1]) (String.length subject - text) in
    let name = String.sub subject text size in
    if size > 0 && String.for_all in_a_host name then Some name else None

(* a name that the certificate has, and this itself if nobody else vouches for it *)
let address (settings : Settings.tls) ~host =
  match fst (both settings.certificate) with
  | [] -> (host, "")
  | own :: _ ->
    let names = List.map (Format.asprintf "%a" X509.Host.pp) (X509.Host.Set.elements (X509.Certificate.hostnames own)) in
    let names = if names = [] then Option.to_list (common_name own) else names in
    let names = List.filter (fun name -> not (String.starts_with ~prefix:"*" name)) names in
    let host = if List.mem "localhost" names then "localhost" else match names with name :: _ -> name | [] -> host in
    let is_alone = X509.Distinguished_name.equal (X509.Certificate.subject own) (X509.Certificate.issuer own) in
    (host, if is_alone then "&tlsCAFile=" ^ settings.certificate else "")

(* A certificate that is asked for may still be missing. *)
let authenticator (settings : Settings.tls) =
  let signed_by file =
    let known = read "certificate" X509.Certificate.decode_pem_multiple file in
    X509.Authenticator.chain_of_trust ~time:(fun () -> Ptime.of_float_s (Unix.gettimeofday ())) known
  in
  let or_none check ?ip ~host = function [] when settings.no_certificate -> Ok None | shown -> check ?ip ~host shown in
  match settings.authorities with
  | None -> None
  | Some _ when settings.any_certificate -> Some (fun ?ip:_ ~host:_ _ -> Ok None)
  | Some file -> Some (or_none (signed_by file))

let server (settings : Settings.tls) =
  let chain, key = both settings.certificate in
  let version = match settings.versions with [ `TLS_1_2 ] -> (`TLS_1_2, `TLS_1_2) | [ `TLS_1_3 ] -> (`TLS_1_3, `TLS_1_3) | _ -> (`TLS_1_2, `TLS_1_3) in
  match Tls.Config.server ?authenticator:(authenticator settings) ~version ~certificates:(`Single (chain, key)) () with
  | Ok config -> config
  | Error (`Msg why) -> wrong "%s: %s" settings.certificate why

(* It asks itself, and so has its own certificate to show, and nobody else's to trust. *)
let client (settings : Settings.tls) =
  let chain, key = both settings.certificate in
  match Tls.Config.client ~authenticator:(fun ?ip:_ ~host:_ _ -> Ok None) ~certificates:(`Single (chain, key)) () with
  | Ok config -> config
  | Error (`Msg why) -> wrong "%s: %s" settings.certificate why
