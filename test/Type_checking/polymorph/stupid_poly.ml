let make = fun x ->
  let f = fun y -> x in
  f
in
let a = make true in
a 42