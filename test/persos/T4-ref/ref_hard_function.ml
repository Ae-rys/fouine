let (x,y) = ref 0,0 in 
let f a = prInt !x in
x := 1;
f x