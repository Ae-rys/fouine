let y = 1 in 
let x = ref (y) in 
let f a = a * (!x) in 
x := 1; 
let x = 0 in prInt (f 1)