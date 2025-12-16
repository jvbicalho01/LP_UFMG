val a = 5;
a + 3;

fun square x = x * x;
square 3;

fun double x = x + x;
double 5;

a;

let 
    val b = 5 
in 
    b + 3 
end;

datatype expr = 
         IConst of int |
         Prim2 of string * expr * expr |
         Var of string |
         Let of string * expr * expr;

fun lookup [] _ = raise Match
  | lookup ((k:string, v)::t) id = 
    if id = k then v else lookup t id;

(* The equivalent expression for the SML expression -
let val z = 17 in z + z end *)


val e1 = Let("z", IConst 13, Prim2("+", Var "z", Var "z"));

fun eval (e:expr) (st: (string * expr) list) : int = 
    case e of  
        (IConst i) => i |
        (Var v) => eval (lookup st v) st |
        (Prim2(f, e1, e2)) => 
            let
                val v1 = (eval e1 st);
                val v2 = (eval e2 st)
            in 
                case f of
                    ("+") => v1 + v2 |
                    ("-") => v1 - v2 |
                    ("*") => v1 * v2 |
                    ("/") => v1 div v2 |
                    _ => raise Match
            end |
        (Let(v, e1, e2)) => 
            let
                val vv = eval e1 st
                val st' = (v, IConst vv) :: st
            in   
                eval e2 st'
            end;

e1;
eval e1 [];

(* let val z = 13 in (let val z = 50 in 100 * z end) + z end; *)

val e5 = Let ("z", IConst 13,
             Prim2("+",
                    Let("z", IConst 50,
                    Prim2 ("*", IConst 100, Var "z")
                    ),
                Var "z"
            )
        );

eval e5 [];

(* let val x = 5 in let val y = 2 * x in let val x = 3 in x + y end end end *)

val e6 = Let("x", IConst 5,
            Let("y", Prim2("*", IConst 2, Var "x"),
                Let("x", IConst 3,
                    Prim2("+", Var "x", Var "y")
                    )
                )
            );

eval e6 [];

fun eval (e:expr) (st: (string * expr) list) : int = 
    case e of  
        (IConst i) => i |
        (Var v) => eval (lookup st v) st |
        (Prim2(f, e1, e2)) => 
            let
                val v1 = (eval e1 st);
                val v2 = (eval e2 st)
            in 
                case f of
                    ("+") => v1 + v2 |
                    ("-") => v1 - v2 |
                    ("*") => v1 * v2 |
                    ("/") => v1 div v2 |
                    _ => raise Match
            end |
        (Let(v, e1, e2)) => 
            let
                val vv = eval e1 st;
                val st' = (v, IConst vv) :: st
            in   
                eval e2 st'
            end;

e6;
eval e6 [];

val e7 = Let("y", IConst 49, Prim2("*", Var "x", Prim2("+", IConst 3, Var "y")));

eval e7 [];
eval e7 [("x", IConst 0)];
eval e7 [("x", IConst 1)];

fun isIn x s = 
    case s of
        [] => false |
        (h::t) => if x = h then true else isIn x t;

isIn "a" ["a", "b"];
isIn "c" ["a", "b"];

fun union s1 s2 = 
    case s1 of 
        [] => s2 |
        (h::t) => if isIn h s2 then union t s2 else union t (h::s2);

fun diff s1 s2 = 
    case s1 of
        [] => [] |
        (h::t) => if isIn h s2 then diff t s2 else h::(diff t s2);

val s1 = ["a", "b"];
val s2 = ["b", "c"];

union s1 s2;
diff s1 s2;

fun freeVars e : string list =
    case e of
        IConst _ => [] |
        (Var v) => [v] |
        (Prim2(_, e1, e2)) => union (freeVars e1) (freeVars e2)|
        (Let(v, e1, e2)) => 
            let 
                val fv1 = freeVars e1;
                val fv2 = freeVars e2
            in
                union fv1 (diff fv2 [v])
            end;

e1;
freeVars e1;

e7; 
freeVars e7;

fun closed e = (freeVars e = []);

closed e1;
closed e7;

exception NonClosed;

fun run e = 
    if closed e then   
        eval e []
    else
        raise NonClosed;

run e1;
run e6;
run e7;

datatype expr =
         IConst of int |
         BConst of bool |
         Prim2 of string * expr * expr |
         Prim1 of string * expr |
         Ite of expr * expr * expr |
         Var of string |
         Let of string * expr * expr;

fun intToBool 1 = true |
    intToBool 0 = false |
    intToBool _ = raise Match;   

fun boolToInt true = 1 |
    boolToInt false = 0;

fun eval (e:expr) (st: (string * expr) list) : int =
    case e of
        (IConst i) => i |
        (BConst b) => boolToInt b |
        (Var v) => eval (lookup st v) st |
        (Prim2(f, e1, e2)) => 
            let 
                val v1 = (eval e1 st);
                val v2 = (eval e2 st) 
            in 
                case f of  
                    ("+") => v1 + v2 |
                    ("-") => v1 - v2 |
                    ("*") => v1 * v2 |
                    ("/") => v1 div v2 |
                    ("and") => boolToInt ((intToBool v1) andalso (intToBool v2)) |
                    ("or") => boolToInt ((intToBool v1) orelse (intToBool v2)) |
                    _ => raise Match
            end |
            (Prim1("not", e1)) => boolToInt (not (intToBool (eval e1 st))) |
            (Ite(c, t, e)) => if (intToBool (eval c st)) then eval t st else eval e st |
            (Let(x, e1, e2)) => eval e2 ((x, IConst (eval e1 st))::st) |
            (* We'd achieve dynamic scoping by replacing the above with

            | (Let(x, e1, e2)) => eval e2 ((x, e1)::st)

            *)
            _ => raise Match;