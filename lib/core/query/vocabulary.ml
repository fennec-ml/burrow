type expressions = { compile : vars:Vars.t -> late:bool -> Bson.t -> Expr.t; paths : Bson.t -> string list option }

let all = { compile = (fun ~vars ~late e -> Expr.compile ~vars ~late e); paths = Expr.paths }

type rest = {
  expressions : expressions;
  condition : Vars.t -> Bson.t -> Selector.node;
  schema : Bson.t -> Selector.node;
  place : string -> Bson.t -> Geo.t;
  centre : all:(string * Bson.t) list -> string * Bson.t -> Geo.centre;
  nearest : Geo.centre -> Path.t -> Bson.t -> float * Bson.t;
  reach : Geo.centre -> Geo.t;
}

let missing = 224
let rest = ref None
let texts = ref None
let patterns () = if Option.is_none !texts then texts := Some Pattern.compile

let whole () =
  patterns ();
  if Option.is_none !rest then
    rest :=
      Some
        { expressions = all;
          condition = (fun vars e -> Expr_condition.read (Expr.at_one_time { vars with meta = Scored.lost }) e);
          schema = (fun spec -> let holds = Json_schema.compile spec in Selector.whole ?reads:(Json_schema.reads spec) holds);
          place = (fun name operand -> if name = "$geoIntersects" then Geo.intersects operand else Geo.within name operand);
          centre = Geo.centre;
          nearest = Geo.nearest;
          reach = Geo.reach }

let there part what =
  match !part with
  | Some part -> part
  | None -> Refused.refuse missing "this program has left out %s, which Query.Vocabulary.whole () brings back" what

let pattern ~options text = (there texts "regular expressions") ~options text
let condition vars e = (there rest "$expr").condition vars e
let schema spec = (there rest "$jsonSchema").schema spec
let place name operand = (there rest name).place name operand
let centre ~all operator = (there rest (fst operator)).centre ~all operator
let nearest centre = (there rest "$near").nearest centre
let reach centre = (there rest "$near").reach centre
let computing () = (there rest "expressions in a projection").expressions

(* [{name: 1, secret: 0}] has none, and most projections are of that kind *)
let is_plain : string * Bson.t -> bool = function _, (Bool _ | Int _ | Int64 _ | Float _ | Decimal128 _) -> true | _ -> false

let known =
  { compile = (fun ~vars ~late e -> (computing ()).compile ~vars ~late e);
    paths =
      (function
      | Document fields when List.for_all is_plain fields -> Some []
      | e -> Option.bind !rest (fun rest -> rest.expressions.paths e)) }
