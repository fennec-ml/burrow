(** [[@@deriving collection ~name:"orders"]]: a {!Model}, and [let collection = Collection.v "orders" codec]. *)

open Ppxlib

val expand : loc:location -> type_declaration list -> string -> structure

val deriver : (loc:location -> type_declaration list -> string -> structure) -> Deriving.t
(** Registers [collection]. A rewriter that generates more for a collection, as Fennec's does, gives its own function, which calls {!expand}. *)
