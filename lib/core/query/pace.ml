let make_room = ref ignore
let now () = !make_room ()
let at i = if i land 255 = 255 then now ()
let after n = if n > 4096 then now ()

let sort compare l =
  if List.compare_length_with l 1000 < 0 then List.stable_sort compare l
  else
    let n = ref 0 in
    List.stable_sort (fun a b -> incr n; at !n; compare a b) l
