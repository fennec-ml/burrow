type 'a t = { name : string; codec : 'a Sift.t; mutable indexes : Index.t list }
type declared = Declared : _ t -> declared

let all = ref []
let declared () = List.rev !all

let v ?(indexes = []) name codec =
  let c = { name; codec; indexes } in
  all := Declared c :: !all;
  c

let name c = c.name
let codec c = c.codec
let indexes c = c.indexes
let index c more = c.indexes <- List.fold_left (fun known i -> if List.mem i known then known else known @ [ i ]) c.indexes more
let validator c = Schema.validator c.codec
