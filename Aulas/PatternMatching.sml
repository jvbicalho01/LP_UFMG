(*Como pegar o primeiro caracter de uma lista(string)*)

fun firstChar s = hd (explode s);
(*string -> char*)
firstChar "abc";

explode "abc"; (*expande a string formando uma lista de caraceters*)

(*'a -> 'b*)
(*explode : string -> char list*)
(*'a == string*)
(*hd : 'c list -> 'c*) (*'c == char*) (*'b == 'c*)
(*(explode s) : char list*)
(*'b == char*)

(*Cada função em SML leva exatamente um parâmetro:*)

fun quot (a, b) =  a div b;
quot (6, 2);

val pair = (6, 3);
quot pair;

(*

    fun firstChar s = hd (explode s);
    firstChar "abc" => hd (explode "abc");
                    => hd (#"a", #"b", #"c")
                    => #"a"

    -----------------------------------------

    fun quot (a, b) =  a div b;
    quot (6, 2) => match <(a, b), (6, 2)>
                => {a |-> 6, b |-> 2}
                => a div b
                => 6 div 2
                => 3

*)

fun f (0, a) = a * 1;
f(0, 1);
f(0, 2);
f(1, 2);

fun g (0.0, a) = a * 1;

val (x, y) = (4, "abc");
x;
y;

val (x, y) = ([2, 3, 4], ("jvbs", 3,14));

val [x, y, z] = [1, 2, 3];

fun f l = hd l;
f [1, 2, 3];

fun f (x::xs) = x;
f [1, 2, 3];

fun f (x::_) = x;
f [1, 2, 3];

fun f (_::x::_) = x;
f [1, 2, 3];

fun f 0 = "zero"
  | f 1 = "one"
  | f _ = "whetever";

f 1;
f 0;
f 5;

fun f n = if n = 0 then "zero" else if n = 1 then "one" else "whatever";

f 1;
f 0;
f 5;

fun f (_::x::_) = x
  | f (x::[]) = 0
  | f [] = ~1;

fun fact 0 = 1
  | fact n = n * fact (n - 1);

fact 5;

fun rev [] = [] (*fun rev nil = nil*)
  | rev (h::t) = rev t @ [h];

rev [1, 2, 3];

fun sum [] = 0
  | sum (h::t) = h + sum t;

sum [1, 2, 3];

(*Como escrever funcao que recebe um par de elementos e retorna 
true se forem os mesmos e falso caso contrario*)

fun f (a, b) = if a = b then true else false;
fun f ((a:int), b) = if a = b then true else false;

fun f (a, b) = a = b;

let val x = 1 val y = 2 in x + y end;

(*Como escrever uma função que converte dias em milissegundos?*)

fun days2ms d = 
    let
        val h = d * 24
        val m = h * 60
        val s = m * 60
    in 
        s * 1000
    end;

days2ms 3;

(*Como escrever uma funcao que computa o n-esimo numero de fibonacci?*)

fun fib 0 = 0
  | fib 1 = 1
  | fib n = fib (n - 1) + fib (n - 2);

fib 5;
fib 7;

fun fastFib n =
    let fun fibsFrom 0 = [0]
          | fibsFrom 1 = [1, 0]
          | fibsFrom n = let val a :: b :: l = fibsFrom (n - 1) in
                             (a + b) :: a :: b :: l
                         end
    in
        hd (fibsFrom n)
    end;

fastFib 7;
fastFib 8;