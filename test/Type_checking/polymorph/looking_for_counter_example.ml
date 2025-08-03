let apply_twice f x = f (f x) in
let id x = x in
apply_twice id
