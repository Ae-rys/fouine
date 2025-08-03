let a = ((1,2),(1,2)) in 
let snd c = match c with |a,b -> b in 
prInt(snd (snd a) )