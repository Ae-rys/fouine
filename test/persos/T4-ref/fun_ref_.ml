
let x = ref 0 in let f a = !x in 
  x := 1; prInt (f x)
