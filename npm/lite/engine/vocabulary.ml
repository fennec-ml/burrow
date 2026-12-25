(* The lite edition has regular expressions, and nothing else of what a program can leave out. *)

type expressions = { compile : vars:Vars.t -> late:bool -> Bson.t -> Expr.t; paths : Bson.t -> string list option }

let missing = 224
let whole () = ()
let patterns () = ()
let pattern ~options text = Pattern.compile ~options text
let condition _ _ = Lite.without "expressions"
let schema _ = Lite.without "JSON schemas"
let place _ _ = Lite.without "places"
let centre ~all:_ _ = Lite.without "places"
let nearest _ _ _ = Lite.without "places"
let reach _ = Lite.without "places"
let all = { compile = (fun ~vars ~late e -> Expr.compile ~vars ~late e); paths = Expr.paths }
let known = all
