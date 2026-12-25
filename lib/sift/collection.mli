(** A type and the collection that its documents are in. It holds no connection, so server and browser can share it.

    {[
      module Order = struct
        type t = {
          id : string;
          item : string; [@non_empty]
          total : float; [@min 0.]
          paid : bool;
        }
        [@@deriving collection ~name:"orders"]

        let () = [%index item]
      end
    ]}

    From these lines come [Order.codec], the fields in [Order.Fields], and [Order.collection], which is one of these. {!Typed} finds and writes with it. *)

type 'a t

val v : ?indexes:Index.t list -> string -> 'a Sift.t -> 'a t
val name : _ t -> string
val codec : 'a t -> 'a Sift.t

val index : _ t -> Index.t list -> unit
(** Adds some to those that it has. The same one twice is one. *)

val indexes : _ t -> Index.t list

val validator : _ t -> Bson.t
(** {!Schema.validator} of its type. *)

(** {1 All of them} *)

type declared = Declared : _ t -> declared

val declared : unit -> declared list
(** Every one in the program, in their order: for whoever opens them all when it starts. *)
