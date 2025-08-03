let f g h x = g h x in

let g h x = h x in

let h x = x in

g h 1;
g h
