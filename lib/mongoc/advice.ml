let contains text piece =
  let n = String.length piece in
  let rec from at = at + n <= String.length text && (String.sub text at n = piece || from (at + 1)) in
  from 0

let one_of pieces why = List.exists (contains why) pieces
let all_of pieces why = List.for_all (contains why) pieces

(* The first one that fits. Each system refuses a certificate in words of its own. *)
let of_the_way =
  [ ( one_of [ "Certificate trust failure"; "certificate verify failed"; "Failed certificate verification" ],
      "The certificate of the server is not trusted here, or it is for another name than that in the address. tlsCAFile=/path/to/ca.pem names the one \
       that has signed it" );
    ( one_of [ "decoding error (-9833)"; "alert decode error" ],
      "The server wants to be called by its name, which is in its certificate, and not by an address in numbers. A Burrow does" );
    ( one_of [ "TLS handshake failed" ],
      "Either the server does not speak TLS, or it does not let this machine in: Atlas does that if its access list does not have the machine's address" );
    (one_of [ "expired: [Failed to read " ], "Maybe the server wants TLS, which the address says with tls=true");
    ( all_of [ "[Failed to resolve "; "Topology type: ReplicaSetNoPrimary" ],
      "This name is not known here. If the address does not have it, the replica set has told it, for that is how it calls its members. With \
       directConnection=true the program stays with the server of the address" );
    ( one_of [ "expired. Topology type: ReplicaSetNoPrimary" ],
      "The servers are there, but none of them is the primary of a replica set with this name. In mongosh rs.status() says what the set is called and who is \
       its primary, and rs.initiate() begins a new one" ) ]

let a_set_of_one = Some "One server alone can be a replica set: start it with --replSet main, and call rs.initiate() in mongosh, once"

let of_the_server code why =
  match code with
  | 18 -> Some "A user belongs to a database: to that of the address, unless it names another one, as authSource=admin does"
  | 13436 -> Some "A new replica set is begun with rs.initiate() in mongosh"
  | 40573 -> a_set_of_one
  | 20 when String.starts_with ~prefix:"Transaction numbers" why -> a_set_of_one
  | _ -> None

let behind why = function None -> why | Some advice -> why ^ (if String.ends_with ~suffix:"." why then " " else ". ") ^ advice
let unreachable why = behind why (Option.map snd (List.find_opt (fun (fits, _) -> fits why) of_the_way))
let refused code why = behind why (of_the_server code why)
