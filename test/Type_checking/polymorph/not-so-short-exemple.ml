let compose f g = fun x -> f (g x) in
let id x = x in
let f1 = compose id id in
let f2 = compose ((fun x y -> x+y) 1) (( fun x y-> x*y ) 2) in
(f1 [[]], f2 3)
