let compose = fun f -> fun g -> fun x -> f (g x) in
let inc = fun x -> x in
let r = compose inc inc in
r