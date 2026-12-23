let[@inline] add s a b = let p = ref (a *. b) in s +. !p
let[@inline] products a b c d = let p = ref (a *. b) and q = ref (c *. d) in !p +. !q
