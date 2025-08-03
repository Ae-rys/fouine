let snd (a,b) = b in let c = ((1,2),((1,2),(), [1;(prInt 0;2);], 3::4::[5])) in 
let b = snd c in 
let a1,a2,a3,a4 = b in 
let rec affiche_list l = match l with
| [] -> ()
| x::tl -> prInt x; affiche_list tl 
in affiche_list a3; affiche_list a4; 
if a3 < a4 then prInt (snd a1) else 1