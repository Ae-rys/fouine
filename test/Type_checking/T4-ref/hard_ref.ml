let k = ref 0 in
let f x  = !k*x in 
k := !k+1;
f 1
