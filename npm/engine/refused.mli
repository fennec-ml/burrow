include module type of struct
  include Refusal
end

val taken : Bson.t ref
(** The index and the key of the last {!duplicate}: [{keyPattern: {email: 1}, keyValue: {email: "ada@example.com"}}]. *)
