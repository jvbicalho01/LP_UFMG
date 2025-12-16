val a = 10;

fun f x = x + a;
f 5;

fun app (f, x) = f x;
app (f, 5);

fun g x = 2 * x;

val p = (f, g);

val l = [f, g];

val h = f;
h 5;

app (hd l, 5);

val a = 10;

val f1 = fn x => ~x;
f1 3;
2 + (f1 3);

(* int -> (int -> int) *)
fun f2 x y = x + y;
f2 2 3;
(f2 2);
((f2 2) 3);

val f3 = fn x => fn y => x + y;
f3 2 3;

fun compose f g x = f (g x);

fun f x = x + a;

fun g x = 2 * x;

val l = [f, g];

(hd l) 5;
(hd (tl l) 5);

compose hd tl l 5;

map;

map ~ [1, 2, 3];

map (fn x => ~x) [1, 2, 3];

map (fn x => x + 1) [1, 2, 3];

map (fn x => x ^ " ") ["a", "b", "c"];

fun mymap f (h::t) = (f h) :: (mymap f t)
  | mymap _ [] = [];

mymap (fn x => x + 1) [1, 2, 3];

op +;
mymap (op +) [(1, 2), (2, 3), (4, 5)];
(op +) (1, 2);

foldl;

fun add (x,y) = x + y;
foldl add 0 [1,2,3];

foldl (op +) 0 [1, 2, 3];

foldl (fn (x, y) => x + y) 0 [1, 2, 3];

foldl (op ^) "" ["a", "b", "c"];

(* 

("c" ^ ("b" ^ ("a" ^ "")))

foldl ^ ""                ("a"::"b"::"c"::[])
foldl ^ ("a" ^ "")        ("b"::"c"::[])
foldl ^ "a"               ("b"::"c"::[])
foldl ^ ("b" ^ "a")       ("c"::[])
foldl ^ "ba"              ("c"::[])
foldl ^ ("c" ^ "ba")      []
foldl ^ "cba"             []
"cba"

*)

fun myfoldl f acc (h::t) = myfoldl f (f h acc) t
  | myfoldl _ acc [] = acc;

myfoldl (fn x => fn y => x ^ y) "" ["a", "b", "c"];

foldr;
foldr (op ^) "" ["a", "b", "c"];

(* 

("a" ^ ("b" ^ ("c" ^ "")))

foldr ^ "" ("a"::"b"::"c"::[])
"a" ^ (foldr ^ "" (("b"::"c"::[])))
("a" ^ "b" ^ (foldr ^ "" ("c"::[])))
("a" ^ ("b" ^ ("c" ^ (foldr ^ "" []))))
("a" ^ ("b" ^ ("c" ^ "")))
("a" ^ ("b" ^ "c"))
("a" ^ ("bc"))
"abc"

*)

fun myfoldr f acc (h::t) = f h (myfoldr f acc t)
  | myfoldr _ acc [] = acc;

myfoldr (fn x => fn y => x ^ y) "" ["a", "b", "c"];

fun concat l = foldr (op ^) "" l;
fun concat l = myfoldr (fn x => fn y => x ^ y) "" l;

concat ["a", "b", "c"];

fun concat_reverse l = foldl (op ^) "" l;
fun concat_reverse l = myfoldl (fn x => fn y => x ^ y) "" l;

concat_reverse ["a", "b", "c"];

fun append l1 l2 = foldr (op ::) l2 l1;
append [1, 2] [3, 4];

(*
2 :: [3, 4] -> [2, 3, 4]
1 :: [2, 3, 4] -> [1, 2, 3, 4]
*)

fun pos x = x > 0;
pos 5;
pos ~1;
pos 0;

val l = [1, ~2, 3, ~4];

fun filter p (h::t) = if p h then h::(filter p t) else filter p t
  | filter _ [] = [];

filter pos l;

foldr (fn (x, y) => if pos x then x :: y else y) [] [1, ~2, 3, ~4];

fun other_filter p l = foldr (fn (x, y) => if p x then x::y else y) [] l;

other_filter pos l;