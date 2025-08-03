let id x = x in 
let fake_id = id id in
let x1 = (let y = id id in id) in
let f1 () = [] in
let empty = f1 () in
let f2 () = fun x -> [] in
let wtf = f2 () in
let x2 = (let y = fake_id in id) in
let x3 = (let y = fake_id in y) in
()