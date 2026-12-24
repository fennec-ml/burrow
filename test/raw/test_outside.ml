(* What a calculation asks, copied to where the GC does not come: see outside.h. *)
open Support

external outside : 'a -> 'b -> 'b -> 'a = "burrow_test_outside"

type any = { texts : string list; numbers : float array; big : int64; tree : (int * any option) array; nothing : unit }

let any () =
  let one tree = { texts = List.init 9 (fun n -> String.make n 'x'); numbers = [| 1.5; nan; -0. |]; big = Int64.min_int; tree; nothing = () } in
  one [| (1, None); (2, Some (one [||])) |]

let copied v = outside v 0 0
let equal what expected got = check what (compare expected got = 0)

let%test_unit "it is the same value, and stays when that is gone" =
  let copy = copied (any ()) in
  Gc.compact ();
  equal "all of it" (any ()) copy;
  equal "a list that is longer than the stack" (List.init 1_000_000 Fun.id) (copied (List.init 1_000_000 Fun.id))

let%test_unit "one value in it is replaced by another one, wherever it is" =
  let known = String.make 3 'k' and same_text = String.make 3 'k' and other = String.make 5 'o' in
  equal "that very one" [ [ "a"; other ]; [ other; same_text ] ] (outside [ [ "a"; known ]; [ known; same_text ] ] known other)

let%test_unit "what was computed is there, whether the GC has come by or not" =
  let computed n = Sys.opaque_identity (lazy (String.make n 'l')) in
  let is_nothing v = Obj.is_int (Obj.repr v) in
  let before = computed 3 and after = computed 4 and never = computed 5 in
  ignore (Lazy.force before);
  check "it is still a step away from its value" (Obj.tag (Obj.repr before) = Obj.forward_tag);
  equal "computed just now" [ "lll"; "z" ] (let copy = copied (before, "z") in [ Lazy.force (fst copy); snd copy ]);
  ignore (Lazy.force after);
  Gc.full_major ();
  equal "and long ago" "llll" (Lazy.force (copied after));
  check "not yet" (is_nothing (copied never));
  check "nor what is a function" (is_nothing (fst (copied (Fun.negate, 1))))
