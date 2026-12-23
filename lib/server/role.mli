(** What a login may do. ["*"] stands for every database. *)

type t = Read of string | Read_write of string | Root

val allows : write:bool -> db:string -> t -> bool

val bson : t -> Bson.t
(** As MongoDB names it: [{role: "readWrite", db: "shop"}]. *)

val privileges : t -> Bson.t list
(** What it allows, one by one. *)
