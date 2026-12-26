(* This package has no $rankFusion and no $scoreFusion: they would make it larger for everybody by a thirtieth. *)

type context = { vars : Vars.t; from : string; compile : first:bool -> asked:Bson.t -> Bson.t list -> Pipeline.t * (string * Vars.known) list }

let stages _ name _ = Scoring.without name
let names ~first:_ stages = List.map Stage.of_spec stages
let is_one _ = false
let is_in _ = false
let at_hand host docs = (host, docs)
let check_measured ~own:_ ~is_measured:_ _ = ()
