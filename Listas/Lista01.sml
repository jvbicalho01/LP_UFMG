fun square (x:real) = x * x;
fun quot (a, b) =  a div b;

(* Exercicio 01 *)

fun cube (x:real) = x * x * x;
cube 3.0;

(* Exercicio 02 *)

fun pow (n, e) = if e = 0 then 1 else n * pow(n, e - 1);
pow(5, 2);
pow(5, 3);

(* Exercicio 03 *)

fun rev ([], []) = 0; (*fun rev nil = nil*)
fun sum [] = 0
  | sum (h::t) = h + sum t;

fun sumLists ([], []) = []
  | sumLists (h1::t1, h2::t2) = (h1 + h2)::(sumLists (t1, t2));

sumLists ([10, 26, 32], [24, 38, 40]);

(* Exercicio 04 *)

fun max [] = 0
  | max [x] = x
  | max (x::xs) = 
    let
      val y = max xs
    in 
      if x > y then x else y
    end;

max [1, 2, 3, 4, 5];
max [1, 2, 3, 7, 4, 5];

(* Exercicio 05 *)

fun cumSum ([]) = []
  | cumSum (h::[]) = [h]
  | cumSum (h::m::t) = h::cumSum(h + m::t);

cumSum [1, 2, 3];

(* Exercicio 06 *)

fun greet (name:string) = if name = "" then "Hello nobody" else "Hello " ^ name;
greet ("Joao"); 
greet("");

(* Exercicio 07 *)

fun ehcaracterSeparador (c:char) = 
Char.isSpace(c) orelse
Char.compare(c, #".") = EQUAL orelse
Char.compare(c, #",") = EQUAL orelse
Char.compare(c, #"-") = EQUAL;

fun split (phrase:string) = String.tokens ehcaracterSeparador(phrase);
split("Bom dia, pra-voce");

(* Exercicio 08 *)

fun allTrue ([]) = false
  | allTrue (h::[]) = h
  | allTrue (h::t) = h andalso allTrue (t);

allTrue [true, true, false, true];
allTrue [true, true, true, true];

(* Exercicio 09 *)

datatype dinheiro = Centavos of int | Real of real | Pessoa_Dinheiro of string * real;

fun amount (Centavos x) = x 
  | amount (Real x) = round(x * 100.0)
  | amount (Pessoa_Dinheiro(_, x)) = round(x * 100.0);

fun amount (Centavos N) = N 
  | amount (Real N) = (round (N) * 100)
  | amount (Pessoa_Dinheiro(_, N)) = (round (N) * 100);

val e = Centavos (2);
amount(e);

val e1 = Real (3.0);
amount(e1);

val e2 = Pessoa_Dinheiro("Joao", 5.75);
amount(e2);

round;

Centavos;
Real;
Pessoa_Dinheiro;

100.0 * 2.0;
round 20.67;

2.65 * 100.0;

(* Exercicio 10 *)

datatype Planeta  = Mercurio | Venus | Terra | Marte | Jupiter | Saturno | Urano | Netuno;

fun planetAge (months:int, planet:Planeta) = case planet of
                                              Mercurio => months div 12 * 88 |
                                              Venus => months div 12 * 225 |
                                              Terra => months div 12 * 365 |
                                              Marte => months div 12 * 687 |
                                              Jupiter => months div 12 * 4332 |
                                              Saturno => months div 12 * 10760 |
                                              Urano => months div 12 * 30681 |
                                              Netuno => months div 12 * 60190;
                                        
planetAge(24, Terra);

(* Exercicio 11 *)

datatype btree = Leaf | Node of (btree * int * btree);

fun sumAll Leaf = 0
  | sumAll (Node (t1, n, t2)) = n + sumAll (t1) + sumAll (t2);

val t = Node (Node (Leaf, 1, Leaf), 6, Node (Leaf, 12, Leaf));
sumAll t;

(* Exercicio 12 *)

fun multiPairs ([], _) = [] | multiPairs (_, []) = [] | multiPairs (h1::t1, h2::t2) = h1 * h2 :: multiPairs(t1, t2);
multiPairs([2, 4, 9], [2, 5, 8]);

(* Exercicio 13 *)

fun square (x:int) = x * x;
fun sum (x:int, y:int) = x + y;

fun compose (f, g, x:int, y:int) = f (g (x, y));

fun quadradoDaSoma (x:int, y:int) = compose (square, sum, x, y);
quadradoDaSoma(4, 5);