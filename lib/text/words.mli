(** The words of a text: what lies between the letters that separate words.
    {[
      let found = ref [] in
      Words.iter ~apostrophe:true "Don't stop, 007!" (fun first last -> found := (first, last) :: !found);
      !found = [ (12, 15); (6, 10); (0, 5) ]
    ]} *)

val iter : apostrophe:bool -> string -> (int -> int -> unit) -> unit
(** The places where each word begins and ends, in bytes. The text ends at its first zero byte. [apostrophe] says that ['] belongs to a word. *)

val text_of : string -> string
(** The text up to its first zero byte. *)
