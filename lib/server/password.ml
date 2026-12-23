open Query

(* What SASLprep (RFC 4013) leaves as it is, of the signs that passwords are made of: from Latin, Greek, Cyrillic, Armenian,
   Georgian, Vietnamese, Japanese, Chinese and Korean, composed as keyboards give them. *)
let plain =
  [| (0x20, 0x7e); (0xa1, 0xa7); (0xbf, 0x131); (0x134, 0x13e); (0x141, 0x148); (0x14a, 0x17e); (0x180, 0x1c3); (0x1cd, 0x1f0); (0x1f4, 0x220); (0x386, 0x386);
     (0x388, 0x38a); (0x38c, 0x38c); (0x38e, 0x3a1); (0x3a3, 0x3ce); (0x400, 0x482); (0x48a, 0x4ce); (0x4d0, 0x4f5); (0x4f8, 0x4f9); (0x500, 0x50f);
     (0x531, 0x556); (0x561, 0x586); (0x10d0, 0x10f8); (0x1e00, 0x1e99); (0x1ea0, 0x1ef9); (0x3041, 0x3096); (0x30a0, 0x30fe); (0x3400, 0x4db5);
     (0x4e00, 0x9fa5); (0xac00, 0xd7a3) |]

let is_plain c = Array.exists (fun (first, last) -> first <= c && c <= last) plain

let check password =
  if password = "" then Refused.refuse 50687 "A password must not be empty";
  let rec go at =
    if at < String.length password then begin
      let d = String.get_utf_8_uchar password at in
      let c = Uchar.to_int (Uchar.utf_decode_uchar d) in
      if c < 0x20 || c = 0x7f then Refused.refuse 50692 "A password must not have control characters in it";
      if not (Uchar.utf_decode_is_valid d && is_plain c) then
        Refused.refuse 50692 "Burrow does not know how SASLprep writes the sign U+%04X, which a password for SCRAM-SHA-256 has to go through" c;
      go (at + Uchar.utf_decode_length d)
    end
  in
  go 0
