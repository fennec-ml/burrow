let make_room = ref ignore
let now () = !make_room ()
let turns = ref 256
let at i = if (i + 1) land (!turns - 1) = 0 then now ()
let after n = if n > 4096 then now ()

(* one for each domain: they would wait for each other *)
let steps = Domain.DLS.new_key (fun () -> ref 0)
let step () = let steps = Domain.DLS.get steps in incr steps; at !steps

let sort compare l =
  if List.compare_length_with l 1000 < 0 then List.stable_sort compare l
  else
    let n = ref 0 in
    List.stable_sort (fun a b -> incr n; at !n; compare a b) l
