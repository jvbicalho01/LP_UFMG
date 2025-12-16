datatype ilist = E | L of int * ilist;
val l = L(1, L(2, L(3, E)));

fun first (L(h, _)) = h
  | first E = raise Match;
first l;
first E;

fun rest (L(_, l)) = l
  | rest E = raise Match;
rest l;
rest E;

fun last E = raise Match
  | last (L(h, E)) = h
  | last (L(h, t)) = last t;
last l;
last E;

datatype rlist = E | L of real * rlist;
val l1 = L(1.0, E);

(* -------------- *)

datatype 'a plist = E | L of 'a * 'a plist;

val l2 = L(1, L(2, L(3, E)));
val l3 = L(1.0, L(2.0, L(3.0, E)));

fun first (L(h, _)) = h
  | first E = raise Match;

fun rest (L(_, l)) = l
  | rest E = raise Match;

fun last E = raise Match
  | last (L(h, E)) = h
  | last (L(h, t)) = last t;

first l2;
first l3;

rest l2;
rest l3;

last l2;
last l3;

(* -------------- *)

fun id x = x;

id l2;
id l3;

fun toTriple x y z = (x, y, z);
toTriple 1 2.0 "a";

(* -------------- *)

type T0 = int * real;
type T1 = int * real;

fun foo (s1:T1) (s2:T0) = (#1 s1, #2 s2);

val x1:T0 = (1, 3.0);
val x2:T1 = (2, 4.0);

foo x2 x1;
foo x1 x2;

val ll1 = L(x1, E);
val ll2 = L(x2, E);

first ll1;
first ll2;

(* -------------- *)

1 < 2;
2 < 1;

1.0 < 2.0;
2.0 < 1.0;

1 + 2;
1.0 + 2.0;

(* -------------- *)

fun maxAux n E = n
  | maxAux n (L(h, t)) = if h > n then maxAux h t else maxAux n t;

fun max E = raise Match
  | max (L(h, t)) = maxAux h t;

val l2 = L(1, L(2, L(3, E)));
val l3 = L(1.0, L(2.0, L(3.0, E)));

max l2;
max l3;

(* -------------- *)

fun max (a, b) = if a > b then a else b;

max (1, 2);
max (1.0, 2.0);