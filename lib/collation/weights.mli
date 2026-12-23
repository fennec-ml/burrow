(** New weights for characters that a language puts between others. *)

val spread : first:int -> last:int -> int -> int -> int
(** [spread ~first ~last n i], the weight of number [i] of [n] as two bytes. The first one is from [first] to [last]. As many as can be have
    a second byte that is 0, for it is not written.
    {[ Weights.spread ~first:0x46 ~last:0x7f 10 0 = 0x4600 ]} *)
