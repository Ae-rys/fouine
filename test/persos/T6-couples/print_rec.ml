let rec f = 
  let y = prInt 3 in
  fun x -> y
in
(f 0) + (f 0)
