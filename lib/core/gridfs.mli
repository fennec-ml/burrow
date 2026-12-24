(** Files in a database, of any size: MongoDB's GridFS, so that [mongofiles] and every driver read what is written here and the
    other way round. A file is a document in [fs.files], and its bytes are in pieces in [fs.chunks].

    {!Burrow_db.Files} is this for every kind of database:
    {[
      let files = Burrow_db.Files.bucket (Burrow_db.collection db) in
      let id = Burrow_db.Files.put files ~filename:"fox.jpg" jpeg in
      Burrow_db.Files.read files id (fun part -> Eio.Flow.copy_string part response)
    ]} *)

val default_chunk_size : int
(** 255 KB. *)

module Make (S : Backend.S) : sig
  type t

  val bucket : ?name:string -> ?chunk_size:int -> (string -> S.collection) -> t
  (** The files called [name] ([fs]), in the collections that the function opens. Makes their indexes. *)

  val put : t -> ?filename:string -> ?metadata:Bson.t -> string -> string
  (** Stores a file and returns its id, a new ObjectId. Several can have the same name. *)

  val write : t -> ?filename:string -> ?metadata:Bson.t -> (unit -> string option) -> string
  (** The same for a file that comes in parts of any size, until [None]. About two megabytes of it are in memory. It is there when all
      of it is; if the function raises, or the fiber is cancelled, nothing of it remains. *)

  val get : t -> string -> string option
  (** The bytes of a file. Raises [Failure] if pieces of it are gone. *)

  val read : t -> ?from:int -> ?length:int -> string -> (string -> unit) -> bool
  (** Gives them out piece by piece, all or a range of them. [false] if there is no such file. Raises [Failure] if pieces of it are gone. *)

  val stat : t -> string -> Bson.t option
  (** Its document: [length], [uploadDate], which {!Query.Calendar.now} said, [filename] and [metadata]. *)

  val named : t -> string -> Bson.t option
  (** That of the newest file with this name. *)

  val all : t -> Bson.t list

  val remove : t -> string -> unit
end
