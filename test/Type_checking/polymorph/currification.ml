let curry f = fun x y -> f (x, y) in
let uncurry f = fun (x, y) -> f x y in
let f = uncurry ( fun x y -> x + y ) in
let g = curry f in
(f (1, 2), g 1 2)
