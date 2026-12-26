(** What a value is, said once. From that come reading and writing it as a document and as JSON, all that is wrong with it, a [$jsonSchema], and the
    fields that queries are made of.

    {[
      type order = { id : string; item : string; total : float; tags : string list }

      let order =
        Sift.(
          record (fun id item total tags -> { id; item; total; tags })
          |> field doc_id (fun o -> o.id)
          |> field (req "item" (non_empty string)) (fun o -> o.item)
          |> field (req "total" (min_f 0. float)) (fun o -> o.total)
          |> field (opt_list "tags" string) (fun o -> o.tags)
          |> seal)
    ]}

    Nobody has to write that: [[@@deriving model]] of [burrow.ppx] does it, from the type alone.
    {[
      module Order = struct
        type t = { id : string; item : string; [@non_empty] total : float; [@min 0.] tags : string list } [@@deriving model]
      end

      let saved = Sift.to_bson Order.codec { id = "a1"; item = "shovel"; total = 40.; tags = [] }
      let read = Sift.decode_json Order.codec {|{"_id": "a1", "item": "", "total": -1}|}
    ]}

    [read] is an [Error] here, with everything that is wrong: the [item] is empty, and the [total] is below 0. *)

type 'a t

(** {1 There and back} *)

(** Where something is wrong and what. [path] are the fields down to it, the outermost first. For somebody who says it in another language there are the [code]
    and what belongs to it, as [("n", "80")]. The codes are [required], [type], [json], [finite], [taken], [check] for a function of yours, and
    those of the checks: [min_len], [max_len], [pattern], [one_of], [min], [max], [multiple_of], [min_items], [max_items] and [unique_items]. *)
type error = { path : string list; msg : string; code : string; params : (string * string) list }

val decode : 'a t -> Bson.t -> ('a, error list) result
(** A document to a value, or all that is wrong with it. A whole number is taken in whichever of MongoDB's three types it is, and a date also as its
    milliseconds. *)

val to_bson : 'a t -> 'a -> Bson.t
(** Without asking whether the value meets the checks. *)

val validate : 'a t -> 'a -> (unit, error list) result

val encode_checked : 'a t -> 'a -> (Bson.t, error list) result
(** {!validate} and {!to_bson}: for what is written to a database. *)

val decode_json : 'a t -> string -> ('a, error list) result
(** Of JSON as an API speaks it: an id is a text there, and a date its milliseconds. For JSON that knows MongoDB's types there is {!Burrow_core.Ejson}. *)

val encode_json : 'a t -> 'a -> string
(** A record, or whatever the codec is of, as JSON, the way {!decode_json} reads it. A number that is not finite becomes [null]. *)

val json_of_bson : Bson.t -> string
(** The same for a document without a type. *)

(** For whoever has to refuse a value and cannot return why. *)
exception Invalid of error list

val err : ?code:string -> ?params:(string * string) list -> string list -> string -> error
(** [err path msg] *)

val error_to_string : error -> string
val errors_to_string : error list -> string

(** {1 Values} *)

val string : string t
val int : int t

val float : float t
(** Neither infinite nor not a number, which would spoil every sum. *)

val float_nonfinite : float t
val bool : bool t

val date : int64 t
(** Milliseconds since 1970, and a [Date] in the database. *)

val id : string t
(** An [_id]. A text of 24 small hexadecimal digits is an ObjectId in the database. *)

val bson : Bson.t t
(** Anything. *)

val unit : unit t
(** [null] *)

val list : 'a t -> 'a list t
val option : 'a t -> 'a option t

val str_map : 'a t -> (string * 'a) list t
(** A document whose names are data as well, as [{de: "Hallo", fr: "Salut"}]. *)

val enum : (string * 'a) list -> 'a t
(** One of these, stored by its name: [enum [ ("open", Open); ("done", Done) ]]. *)

val conv : ('a -> ('b, string) result) -> ('b -> 'a) -> 'a t -> 'b t
(** Another type, stored as this one: [conv read write string]. [read] can refuse, and says why. *)

val map : ('a -> 'b) -> ('b -> 'a) -> 'a t -> 'b t
(** {!conv} that never refuses. *)

val from_string : 'a t -> 'a t
(** Reads a number, a date or a yes also from a text, as a form or an address sends them. It is written as before. *)

val fix : ('a t -> 'a t) -> 'a t
(** A type that contains itself:
    {[
      type comment = { text : string; answers : comment list }

      let comment =
        Sift.(
          fix (fun comment ->
              record (fun text answers -> { text; answers })
              |> field (req "text" string) (fun c -> c.text)
              |> field (opt_list "answers" comment) (fun c -> c.answers)
              |> seal))
    ]} *)

(** {1 Checks}

    Each is put around a value, as many as are needed: [string |> non_empty |> max_len 80]. All that are not met are told, in the words of [msg] if there is one:
    [non_empty ~msg:"Who are you?" string]. *)

val check : ?msg:string -> ('a -> bool) -> 'a t -> 'a t
(** Anything else. It stays with the program: a {!Schema} knows nothing of it. *)

val non_empty : ?msg:string -> string t -> string t
val min_len : ?msg:string -> int -> string t -> string t

val max_len : ?msg:string -> int -> string t -> string t
(** In characters, as people and MongoDB count them. *)

val one_of : ?msg:string -> string list -> string t -> string t
val email : ?msg:string -> string t -> string t

val url : ?msg:string -> string t -> string t
(** With [http] or [https]. *)

val slug : ?msg:string -> string t -> string t
(** Small letters, digits and dashes. *)

val pattern : ?msg:string -> string -> string t -> string t
(** A regular expression, as [^[A-Z]{2,3}-\d+$], that means the same here, in a browser and in MongoDB. It has no groups and no [|], and in return no text can make it
    slow.
    Raises [Invalid_argument] for a pattern with anything else in it *)

val min_i : ?msg:string -> int -> int t -> int t
val max_i : ?msg:string -> int -> int t -> int t
val positive_i : ?msg:string -> int t -> int t
val min_f : ?msg:string -> float -> float t -> float t
val max_f : ?msg:string -> float -> float t -> float t
val positive : ?msg:string -> float t -> float t
val non_negative : ?msg:string -> float t -> float t
val multiple_of : ?msg:string -> float -> float t -> float t
val min_items : ?msg:string -> int -> 'a list t -> 'a list t
val max_items : ?msg:string -> int -> 'a list t -> 'a list t
val unique_items : ?msg:string -> 'a list t -> 'a list t

(** These two change the value, there and back, before anything is checked. *)

val trim : string t -> string t
val lowercase : string t -> string t

(** {1 Records} *)

type 'a field
(** The name of a field in a document, and what is in it. *)

val req : string -> 'a t -> 'a field
(** Has to be there. *)

val opt : string -> 'a t -> 'a option field
(** [None] is stored by leaving the field out, and is read where it is missing or [null]. *)

val opt_list : string -> 'a t -> 'a list field
(** The same for an empty list. *)

val dft : string -> 'a t -> 'a -> 'a field
(** Is read as this where it is missing: for a field that is new in a type which has documents already. *)

val doc_id : string field
(** The [_id]. *)

val dot : _ field -> 'a field -> 'a field
(** A field of an embedded type: [dot Fields.author Author.Fields.name] is [author.name]. *)

val each : 'a list field -> 'a field
(** What lies in a list, to a database a value of the field as well. *)

type ('r, 'k) builder

val record : 'k -> ('r, 'k) builder
(** Begins with the function that makes the record of its fields. *)

val field : 'a field -> ('r -> 'a) -> ('r, 'a -> 'k) builder -> ('r, 'k) builder

val checking : ('r -> bool) -> string -> ('r, 'k) builder -> ('r, 'k) builder
(** A check of several fields: [checking (fun t -> t.from < t.till) "has to end after it begins"]. *)

val seal : ('r, 'r) builder -> 'r t

(** {1 Variants}

    Documents of several kinds in one collection, and a field that says which one it is.
    {[
      type price = Fixed of float | Auction of { floor : float; step : float }

      let price =
        Sift.(
          variant ~tag:"kind"
            [
              case "fixed"
                (record Fun.id |> field (req "amount" float) Fun.id)
                ~inj:(fun amount -> Fixed amount)
                ~proj:(function Fixed amount -> Some amount | _ -> None);
              case "auction"
                (record (fun floor step -> (floor, step)) |> field (req "floor" float) fst |> field (req "step" float) snd)
                ~inj:(fun (floor, step) -> Auction { floor; step })
                ~proj:(function Auction { floor; step } -> Some (floor, step) | _ -> None);
            ])
    ]} *)

type 'r case

val case : string -> ('a, 'a) builder -> inj:('a -> 'r) -> proj:('r -> 'a option) -> 'r case
val variant : tag:string -> 'r case list -> 'r t

(** {1 What else follows} *)

val equal : 'a t -> 'a -> 'a -> bool
val compare : 'a t -> 'a -> 'a -> int

val default : 'a t -> 'a
(** An empty value to begin with, in a form: [""], [0], [[]], [None], and the defaults of fields that have one. It need not meet the checks. *)

(** {1 As data}

    For whoever makes something else out of a type: a form, a page of an API. *)

type hint =
  | H_none  (** a function of yours *)
  | H_min_len of int
  | H_max_len of int
  | H_pattern of string
  | H_enum of string list
  | H_min of float
  | H_max of float
  | H_multiple_of of float
  | H_min_items of int
  | H_max_items of int
  | H_unique_items

type view =
  | V_string
  | V_int
  | V_float
  | V_bool
  | V_date
  | V_id
  | V_bson  (** anything, and also a type that contains itself *)
  | V_unit
  | V_list of view
  | V_option of view
  | V_map of view
  | V_check of hint * view
  | V_obj of (string * bool * view) list  (** the name of each field, and whether it has to be there *)
  | V_variant of string * (string * (string * bool * view) list) list

val view : _ t -> view

(** {2 One field} *)

val field_name : _ field -> string
val field_view : _ field -> view
val field_required : _ field -> bool

val field_get : 'a field -> Bson.t -> ('a, error list) result
(** Only this one out of a document. *)

val field_validate : 'a field -> 'a -> (unit, error list) result

val field_elem_validate : 'a list field -> 'a -> (unit, error list) result
(** For one that is added to the list. How many there may be is not asked. *)

val field_enc : 'a field -> 'a -> Bson.t
val field_elem_enc : 'a list field -> 'a -> Bson.t

val field_absent : 'a field -> 'a option
(** What it is read as where it is missing. *)

val field_left_out : 'a field -> 'a -> bool
(** Whether this value is stored by leaving the field out. *)

val field_may_miss : _ field -> bool
(** Whether a document can be without a value there. *)

val field_names : _ t -> string list

(** {2 For [[@@deriving]]}

    A record at once: {!val-record} and {!val-field} make it with one call for each of its fields. *)

type 'r member
type source

val member : 'a field -> ('r -> 'a) -> 'r member
val pull : source -> 'a field -> 'a
val fields : 'r member list -> (source -> 'r) -> 'r t
