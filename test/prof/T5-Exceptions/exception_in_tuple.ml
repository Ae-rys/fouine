try
let (a,b,c,d) = (prInt 0; raise (E 0)),(prInt 1; raise (E 3)),(prInt 2; raise (E 0)),(prInt 3) in a
with | E 0 -> prInt 8