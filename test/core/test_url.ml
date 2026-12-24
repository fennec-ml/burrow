open Burrow_core.Url

let is expected address = Hunt_unit.check_eq address ~expected ~got:(parse address)
let refused address = Result.is_error (parse address)
let on_disk ?endpoint ?(durability = Full) dir db = Ok (Burrow { dir; db; endpoint; durability })

let endpoint ?(host = "127.0.0.1") ?(port = 27017) ?login ?tls ?(read_only = false) ?replica_set () = { host; port; login; tls; read_only; replica_set }

let%test_unit "memory" = is (Ok Memory) " :memory: "
let%test_unit "a path alone is a database on disk, with no endpoint" = is (on_disk "/var/lib" "app") "burrow:///var/lib/app"

let%test_unit "what a write waits for" =
  List.iter
    (fun (option, durability) -> is (on_disk ~durability "/tmp" "x") ("burrow:///tmp/x?" ^ option))
    [ ("sync=full", Full); ("sync=relaxed", Relaxed); ("sync=none", No_sync); ("nosync", No_sync); ("nosync=false", Full); ("nosync&sync=none", No_sync) ]

let%test_unit "a host and port open an endpoint" =
  is (on_disk "/srv" "main" ~endpoint:(endpoint ~host:"0.0.0.0" ~port:4000 ())) "burrow://0.0.0.0:4000/srv/main"

let%test_unit "the port is 27017 and the host this machine unless named" =
  is (on_disk "/srv" "main" ~endpoint:(endpoint ~port:1 ())) "burrow://:1/srv/main";
  is (on_disk "/srv" "main" ~endpoint:(endpoint ~host:"localhost" ())) "burrow://localhost/srv/main"

let%test_unit "an IPv6 host stands in brackets" =
  is (on_disk "/srv" "main" ~endpoint:(endpoint ~host:"::1" ~port:5 ())) "burrow://[::1]:5/srv/main"

let%test_unit "a login may hold any character" =
  is
    (on_disk "/srv" "main" ~endpoint:(endpoint ~login:("ad@min", "p:/?") ~read_only:true ()))
    "burrow://ad%40min:p%3a%2F%3f@127.0.0.1/srv/main?readonly"

let%test_unit "a replica set has a name, and options have capitals or not, as in a server's address" =
  let main = on_disk "/srv" "main" ~endpoint:(endpoint ~replica_set:"main" ()) in
  is main "burrow://127.0.0.1/srv/main?replicaset=main";
  is main "burrow://127.0.0.1/srv/main?replicaSet=main"

let%test_unit "tls names its files" =
  is
    (on_disk "/srv" "main" ~endpoint:(endpoint ~tls:("/a.pem", "/b.pem") ()))
    "burrow://127.0.0.1/srv/main?tls&cert=/a.pem&key=/b.pem"

let%test_unit "a mistake is refused, not guessed at" =
  List.iter
    (fun a -> if not (refused a) then failwith a)
    [ ""; "/var/lib/app"; "burow:///x"; "burrow://"; "burrow:///"; "burrow://h:1"; "burrow://h:port/x"; "burrow://h:99999/x";
      "burrow://user@h/x"; "burrow:///x?readnoly"; "burrow:///x?nosync=maybe"; "burrow:///x?sync"; "burrow:///x?sync=often"; "burrow:///x?sync=full&nosync";
      "burrow://h:1/x?tls"; "burrow:///x?readonly"; "burrow://h:1/x?replicaset"; "burrow://h:1/x?replicaset="; "burrow:///x?replicaset=main" ]

let%test_unit "a path that lacks a slash is no host" =
  match parse "burrow://tmp/shop/main?nosync" with
  | Error why -> Hunt_unit.check why (Hunt_unit.contains why "burrow:///tmp/shop/main.")
  | Ok _ -> failwith "it would listen at a host called tmp"

let%test_unit "a server's database is in its address, or it is test" =
  is (Ok (Mongo { uri = "mongodb://a:b@h1,h2/shop?w=1"; db = "shop" })) "mongodb://a:b@h1,h2/shop?w=1";
  is (Ok (Mongo { uri = "mongodb+srv://h/?w=1"; db = "test" })) "mongodb+srv://h/?w=1";
  is (Ok (Mongo { uri = "mongodb://a:b/c?d@h/shop"; db = "shop" })) "mongodb://a:b/c?d@h/shop"

let%test_unit "options that nobody knows are mistakes in a server's address too" =
  List.iter
    (fun options -> if refused ("mongodb://h/?" ^ options) then failwith options)
    [ ""; "retryWrites=true&w=majority&appName=Cluster0"; "ssl=true&replicaSet=globaldb&retrywrites=false&maxIdleTimeMS=120000&appName=x"; "maxPoolSize=0" ];
  List.iter
    (fun options -> if not (refused ("mongodb://h/?" ^ options)) then failwith options)
    [ "tsl=true"; "w=1&maxPoolSise=5"; "maxPoolSize=-1"; "waitQueueTimeoutMS=soon"; "connectTimeoutMS="; "proxyHost=there" ]

let%test_unit "and the mistake is named" =
  match parse "mongodb://ops:pass@h/shop?w=1&maxPoolSise=5" with
  | Error why -> Hunt_unit.check why (Hunt_unit.contains why "maxPoolSise")
  | Ok _ -> failwith "it is none"

let%test_unit "what is wrong is told without the login" =
  List.iter
    (fun address ->
      match parse address with
      | Error why when Hunt_unit.contains why "secret" -> failwith why
      | _ -> ())
    [ "burrow://ops:secret/x"; "mongodb://ops:p@h?secret=1@h/x"; "mongodb://ops:pass?secret"; "mongodb://ops:p@secret@h/x"; "burow://ops:secret@h/x" ]
