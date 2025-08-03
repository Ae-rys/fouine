prInt (
  let (x,y) = (ref 0, ref 1) in
  let f a = !x * !y in 
  x := 1; f 0
  )