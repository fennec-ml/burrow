(* The lite edition has no pipelines. *)

let of_collection _ _ ~named:_ = Lite.without "pipelines"
let of_objects _ _ ~named:_ = Lite.without "pipelines"
