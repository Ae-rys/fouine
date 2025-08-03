let f x y = x + !y in 
let r = ref 10 in 
let g = f 2 in 
let res = g r in prInt res