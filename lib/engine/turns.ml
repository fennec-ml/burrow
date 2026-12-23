let key : (unit -> unit) Eio.Fiber.key = Eio.Fiber.create_key ()

(* outside of Eio, and in what C calls, there is no fiber *)
let mine () = match Eio.Fiber.get key with step -> step | exception Effect.Unhandled _ -> None

(* a program that has no use for this pays nothing *)
let used = ref false

let begin_to_use () =
  used := true;
  Query.Pace.make_room := fun () -> match mine () with Some step -> step () | None -> ()

let taking step f =
  if not !used then begin_to_use ();
  Eio.Fiber.with_binding key step f

let alone f = if !used && Option.is_some (mine ()) then Eio.Fiber.without_binding key f else f ()

let lent f =
  match if !used then mine () else None with
  | Some step -> fun x -> Eio.Fiber.with_binding key step (fun () -> f x)
  | None -> f
