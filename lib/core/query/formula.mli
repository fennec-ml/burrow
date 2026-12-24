(** Expressions as data, for who computes them for many documents at once: lib/raw does it in C.

    What an expression is made of are nodes, and each has a number. What occurs twice is one node, also in different expressions:

    {[
      let price = Bson.doc [ ("$multiply", Bson.array [ Bson.str "$price"; Bson.str "$count" ]) ] in
      let with_tax = Bson.doc [ ("$multiply", Bson.array [ price; Bson.str "$rate" ]) ] in
      let paths = Dynarray.create () in
      let field path = Dynarray.add_last paths path; Dynarray.length paths - 1 in
      let formula = Option.get (Query.Formula.compile ~field [ Query.Expr.compile price; Query.Expr.compile with_tax ]) in
      (* three fields and two products *)
      Array.length formula.nodes = 5 && formula.results = [| 2; 4 |] && Dynarray.length paths = 3
    ]}

    A node has a value for each row. The rows of the first level are documents. A loop over an array has a level of its own, whose rows are the elements of
    the arrays that all rows of the level above have: so what is computed for each element is computed for many at once as well, and what does not depend on
    the element is so once for each document.

    Nobody has to know everything: where a node has no value for a row, or fails, {!Expr.run} is asked. So no node says how it fails. *)

(** Those of the expressions with the same meaning, but for a few. All take null, and what is missing, as they do. lib/raw has them in the same order. *)
type operator =
  | Add
  | Subtract
  | Multiply
  | Divide
  | Mod
  | Abs
  | Ceil
  | Floor
  | Round  (** to a number of places, if there is a second argument *)
  | Trunc
  | Sqrt
  | Exp
  | Ln
  | Log10
  | Log
  | Pow
  | Sigmoid
  | Sin
  | Cos
  | Tan
  | Asin
  | Acos
  | Atan
  | Atan2
  | Sinh
  | Cosh
  | Tanh
  | Asinh
  | Acosh
  | Atanh
  | To_radians
  | To_degrees
  | Equal
  | Different
  | Less
  | At_most
  | More
  | At_least
  | Compare
  | Both  (** the later ones are only looked at where the first ones do not decide, as with the next four *)
  | Either
  | Not
  | Choose  (** a test, the value if it holds, another test, and so on, and at the end the value if none does *)
  | First_there  (** that is not null; the last one as it is *)
  | After  (** the last one, and all the others are computed too, for they may fail *)
  | Type_of
  | Is_number
  | Is_array
  | Size_in_bytes
  | Field_of  (** its name, and the document *)
  | Array_of  (** an array of all these *)
  | Size  (** this one and those that follow also take what a loop gives, see [Over] *)
  | Element_at
  | First
  | Last
  | Is_among
  | Any
  | Every
  | Sum
  | Average
  | Least
  | Greatest
  | Deviation_of_all
  | Deviation_of_some
  | Clock_time  (** What the clocks of a zone show at a date, as the date at which those of UTC show it: the date, and {!clocks}. All parts are of that. *)
  | Year_of
  | Month_of
  | Day_of
  | Hour_of
  | Minute_of
  | Second_of
  | Millisecond_of
  | Weekday_of
  | Day_of_year
  | Week_of
  | Iso_weekday_of
  | Iso_week_of
  | Iso_year_of
  | Start_of  (** Where a unit of time begins: the date and how units are counted, and for days and longer ones what clocks show, that, and {!clocks}. *)
  | Text_of_date  (** what clocks show, a format, and if that asks how far they are ahead the date as well *)
  | Units_between  (** what clocks show at two dates, how the units are counted, and if these are not days the dates as well *)

(** What happens to each element: it goes on only if this is true, or this is what goes on in its place. *)
type step = Passes of int | Becomes of int

type over = { level : int; walk : int; steps : step array; value : int }
(** All elements are gone through, and for each that has passed all steps there is this [value]. Of what is found out by going over the same level each has the
    number of a [walk]: if that is larger it can need what the others have found. *)

type node =
  | Unknown  (** nobody but {!Expr.run} knows *)
  | Seldom  (** the same, but it is seldom asked: who comes here has made a mistake, or has an array on the way to what others have in documents *)
  | Constant of string  (** a document that has only this, and its name is empty; nothing for {!Term.missing} *)
  | Field of int * int  (** of this level, what is at its path with this number, as an expression finds it. -1 is the whole row. *)
  | Place of int  (** the number of the element in its array *)
  | So_far of int  (** what the turn before has left *)
  | Outer of int * int  (** for a row of this level: what a node of the level above has where it belongs to. For a turn also one of the elements. *)
  | Along of Path.t * int  (** a path in this value *)
  | Object of string array * int array  (** with these names, but for what is missing *)
  | Call of operator * int array
  | Over of operator * over  (** the same as [Call] of an array of all these values *)
  | Reduce of { over : over; turns : int; first : int; next : int }
      (** what is there [first], and then for each element the [next] one: a node of the level [turns] *)
  | Meets of { test : Selector.test; asked : asked; value : int }
      (** Whether a document passes this {!Selector.At}, which goes its own way along a path: it looks into an array, and takes a number for one of the
          elements. *)

(** Where the path of a condition is with the value that it is asked of. *)
and asked =
  | The_field  (** both are the same field of the documents *)
  | The_value  (** the path ends there *)
  | In_the_value  (** it goes on in there *)

(** What the rows are. *)
type rows =
  | Documents
  | Elements_of of { input : int; loose : bool }
      (** of the arrays that this node of the level above has. [loose]: another value is an element by itself. *)
  | Turns_over of int  (** one element of this level after the other, for each row of the level above at the same time *)

type level = { above : int; rows : rows; paths : Path.t array  (** but for documents, whose fields have the numbers of somebody else *) }

type t = {
  nodes : node array;  (** each after all that it needs *)
  levels : level array;  (** the first one is that of the documents, and each comes after the one above *)
  results : int array;  (** first the gates, and then a node for each expression, or -1 for one of which only {!Expr.run} knows something *)
  gates : int;  (** So many of the results, the first ones, have to be true for a row that counts. The later ones are not asked where one is not. *)
}

val compile :
  field:(Path.t -> int) -> ?collation:Collation.t -> ?test:Selector.test -> ?front:Pipeline.t -> ?is_told:(int -> bool) -> Expr.t list -> t option
(** @param field gives a number to each field of the documents that is needed, always the same for the same path
    @param collation the one by which all has been compiled
    @param test what has to hold for a document before all else: the first gate
    @param front
      Stages through which each document goes before anything is computed of it: they let it through, or make another one of it. What they compute
      are nodes like all others, each [$match] is a gate, and so is one more if something can fail behind the last of them.
    @param is_told
      whether somebody asks {!Expr.run} for the value of this expression wherever the formula has none, for each document that counts. Then no gate
      is needed for what only it can fail in.
    @return [None] if the test asks or a stage does something of which only {!Expr.run} knows *)

(** {1 Dates} *)

type clocks
(** What the clocks of a zone show, as lib/raw reads it. *)

val clocks : (int64 * int * bool) list -> until:int64 -> clocks
(** [(since, ahead, is_summer)]: since then they are ahead of UTC by so many milliseconds, and that is summer time or not. The earliest one comes first, and
    counts for all times before it as well. Of what is later than [until] only {!Expr.run} knows. *)

val furthest : int64
(** The last [until] that there can be: more than 30,000 years away. *)

val clocks_of : (Calendar.zone -> clocks option) ref
(** Those of a zone that {!Calendar.zones} has found, if somebody knows when they are changed there. [Burrow_system.install] has it know those of the
    machine. *)

(** {1 What it reads} *)

val reads_only_fields : t -> bool
(** Whether that is all that has to be known of a document, but for single ones of which only {!Expr.run} knows something. lib/raw leaves loops to that as
    well for now. *)

val is_by : Collation.t option -> Selector.condition -> bool
(** Whether it says of texts nothing but what this collation does, for who has the letters of one only. *)

val each_condition : others:bool -> (Selector.condition -> bool) -> Selector.test -> bool
(** Whether this holds for each condition of a test, and [others] for what asks the document as a whole. *)

val is_asked_there : Selector.condition -> bool
(** Whether lib/raw knows what it says of most values. If not, {!Matcher.matches} is asked for nearly every document. *)

val is_long : Path.t -> bool
(** Whether it has more names than {!longest}: who follows it calls itself for each, and can have a small stack. *)

val longest : int
(** So many names a path may have here. *)
