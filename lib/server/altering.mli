(** Collections that become other ones: [collMod], [convertToCapped] and [cloneCollectionAsCapped]. *)

val fields : (string * Fields.kind) list

val change : Ask.t -> Answer.t
(** [collMod] *)

val cap_fields : (string * Fields.kind) list

val cap : Ask.t -> Answer.t
(** [convertToCapped] *)

val copy_fields : (string * Fields.kind) list

val copy : Ask.t -> Answer.t
(** [cloneCollectionAsCapped] *)
