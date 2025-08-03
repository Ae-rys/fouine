try
  let (a,b) = (0; raise (E 0)),(0; raise (E 0)) in a
  with | E 0 -> 8
