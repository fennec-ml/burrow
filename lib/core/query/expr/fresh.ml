open Term

(* What is not the same each time; nothing here is an argument. *)
let without_arguments code made c =
  match c.arg with
  | Document [] | Array [] -> made c
  | v -> needs (match v with Document _ | Array _ -> code | _ -> 10065) c.op "{}" v

let random_byte _ = int_of_float (256. *. Id.random ())

(* the fourth version, which is random but for the bits that say so *)
let uuid _ =
  let byte i = match i with 6 -> (random_byte i land 0x0f) lor 0x40 | 8 -> (random_byte i land 0x3f) lor 0x80 | _ -> random_byte i in
  Bson.Binary { subtype = 4; data = String.init 16 (fun i -> Char.chr (byte i)) }

let object_id c =
  if c.arg <> Document [] then needs 9 c.op "{}" c.arg;
  Computed (fun _ -> Object_id (Id.object_id ()))

let find : string -> (call -> t) option = function
  | "$rand" -> Some (without_arguments 3040501 (fun _ -> Computed (fun _ -> Float (Id.random ()))))
  | "$createUUID" -> Some (without_arguments 10081901 (fun _ -> Computed uuid))
  | "$createObjectId" -> Some object_id
  | "$currentDate" -> Some (without_arguments 9428201 (fun c -> build c (String "$$NOW")))
  | _ -> None
