(*  

Linguagem (de programção):

1) Sintaxe: a forma como específicamos aquilo que pode ser
            escrito em uma linguagem

            "25 + 5 - 6"

2) Semântica: como interpretar as senteças escritas seguindo
              as normas de sintaxe

              24

(-----------------------------------)

P -> Parsing (Tokenização) -> AST (arvore sintática abstrata)

Sintaxe concreta -> sintaxe abstrata

"25 + 5 - 6" ->        -
                      / \
                    +     6
                   / \
                  25  5

AST -> Interpretação (interpretador) -> Resultado

AST -> Compiladores -> código de máquina

(-----------------------------------)

G = < N(não terminais), T(terminais), 
    delta (regras de produção), S(não terminal inicial)>

E := E + E | E - E | ICONST  } delta
ICONST := = [0 - 9]^t         } delta

N := {E, ICONST}
T := [0 - 9]^t U {+, -}
S = E 

*)

datatype expr = IConst of int | Plus of expr * expr | Minus of expr * expr;

val e1 = IConst 13;

(*

  -
 / \
3   4
 
*)

val e2 = Minus(IConst 3, IConst 4);

(*

        -
       / \
     +    6
     / \
    25  5

*)

val e3 = Minus (Plus (IConst 25, IConst 5), IConst 6);

fun eval (IConst i) = i 
  | eval (Plus (e1, e2)) = (eval e1) + (eval e2)
  | eval (Minus (e1, e2)) = (eval e1) - (eval e2);

e1;
eval e1;

e2; 
eval e2;

e3;
eval e3;

(*

Evaluating arithmetic expressions with a “cutoff subraction”,
i.e. one that only produces non-negative results

*)

fun eval2 (IConst i) = i
  | eval2 (Plus (e1, e2)) = (eval e1) + (eval e2)
  | eval2 (Minus (e1, e2)) = 
    let val r = (eval e1) - (eval e2) in
        if r < 0 then
            0
        else
            r
    end;

e2;
eval e2;
eval2 e2;

(*

L1 = expr + eval
L2 = expr + eval2

*)

datatype bexpr = BConst of bool | Not of bexpr | And of bexpr * bexpr | Or of bexpr * bexpr;

val b1 = BConst false;
val b2 = Not b1;

fun evalb (BConst b) = b
  | evalb (Not b) = not (evalb b)
  | evalb (And (b1, b2)) = (evalb b1) andalso (evalb b2)
  | evalb (Or (b1, b2)) = (evalb b1) orelse (evalb b2);

b1;
evalb b1;

b2;
evalb b2;

datatype expr = IConst of int | Plus of expr * expr | Minus of expr * expr | Ite of bexpr * expr * expr;

val e1 = IConst 13;
val e2 = Plus (e1, Minus (IConst 10, IConst 30)); 
val e3 = Ite (b1, e1, e2);
val e4 = Ite (b2, e1, e2);

fun eval (IConst i) = i 
  | eval (Plus (e1, e2)) = (eval e1) + (eval e2)
  | eval (Minus (e1, e2)) = (eval e1) - (eval e2)
  | eval (Ite (c, t, e)) = if (evalb c) then (eval t) else (eval e);

eval e1;
eval e2;

e3;
eval e3;

e4;
eval e4;

(*-------------------------------------------------------*)

datatype aexpr =
         IConst of int
         | Plus of aexpr * aexpr
         | Minus of aexpr * aexpr
         | Ite of bexpr * aexpr * aexpr
         | Var of string;

val e1 = Var "x";
val e2 = Plus (IConst 13, e1);

fun eval (IConst i) = i 
  | eval (Plus (e1, e2)) = (eval e1) + (eval e2)
  | eval (Minus (e1, e2)) = (eval e1) - (eval e2)
  | eval (Ite (c, t, e)) = if (evalb c) then (eval t) else (eval e);

val state = [("x", IConst 3), ("y", IConst 78), ("z", IConst 666)];

fun lookup [] _ = raise Match
  | lookup ((k:string, v)::t) id = 
    if id = k then v else lookup t id;

lookup state "x";
lookup state "y";
lookup state "z";
lookup state "t";

fun eval (IConst i) _ = i 
  | eval (Plus (e1, e2)) state = (eval e1 state) + (eval e2 state)
  | eval (Minus (e1, e2)) state = (eval e1 state) - (eval e2 state)
  | eval (Ite (c, t, e)) state = if (evalb c) then (eval t state) else (eval e state)
  | eval (Var x) state = eval (lookup state x) state;

e1;
e2;
state;

val evalOfe1 = eval e1;
evalOfe1 state;
eval e1 state;

eval e2 state;

(*-------------------------------------------------------*)

val e = Minus(Var "x", Var "y");
val s = [("y", Plus(IConst 49, Plus(Var "x", Plus(IConst 3, Var "x"))))];
eval e ([] @ s);
eval e ([("x", IConst 0)] @ s);
eval e ([("x", IConst 1)] @ s);

fun isIn x s = 
  case s of 
      [] => false
    | (h::t) => if x = h then true else isIn x t;

fun union s1 s2 = 
    case s1 of
      [] => s2
    | (h::t) => if isIn h s2 then union t s2 else union t (h::s2);

fun setminus s1 s2 = 
    case s1 of
        [] => []
      | (h::t) => if isIn h s2 then setminus t s2 else h::(setminus t s2);

val s1 = ["x1", "x2"];
isIn "x1" s1;
isIn "x2" s1;
isIn "x3" s1;

val s2 = ["x2", "x3"];

union s1 s2;
setminus s1 s2;

(*-----------------------------------------------------*)

fun isInState n [] = false
    | isInState n ((k:string,_)::t) = n = k orelse isInState n t;

fun freeVars (e : aexpr) (s : (string * aexpr)): string list =
    case e of
        IConst _ => []
      | (Var v) s => if isInState v s then [] else [v]
      | (Plus(e1, e2)) s => union (freeVars e1 s) (freeVars e2 s)
      | (Minus(e1, e2)) s => union (freeVars e1 s) (freeVars e2 s)
      | (Ite(_,e1, e2)) s => union (freeVars e1 s) (freeVars e2 s);

