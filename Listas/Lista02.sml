(* Exercício 1.1 *)

datatype expr = IConst of int |
                Plus of expr * expr |
                Minus of expr * expr |
                Multi of expr * expr |
                Div of expr * expr |
                Max of expr * expr |
                Min of expr * expr |
                Eq of expr * expr |
                Gt of expr * expr;

fun eval (IConst i) = i |
    eval (Plus (e1, e2)) = (eval e1) + (eval e2) |
    eval (Minus (e1, e2)) = (eval e1) - (eval e2) |
    eval (Multi (e1, e2)) = (eval e1) * (eval e2) |
    eval (Div (e1, e2)) = if (eval e2) = 0 then 0 else (eval e1) div (eval e2) |
    eval (Max (e1, e2)) = if (eval e1) > (eval e2) then (eval e1) else (eval e2) |
    eval (Min (e1, e2)) = if (eval e1) < (eval e2) then (eval e1) else (eval e2) |
    eval (Eq (e1, e2)) = if (eval e1) = (eval e2) then 1 else 0 |
    eval (Gt (e1, e2)) = if (eval e1) > (eval e2) then 1 else 0;

val e1 = Max(IConst 3, Plus(IConst 2, IConst 3));
eval e1;

val e2 = Div(Multi(IConst 5, IConst 4), Minus(IConst 4, IConst 4));
eval e2;

(* Exercicio 1.2 *)

datatype area = RConst of real |
                AQuadrado of area |
                ARetangulo of area * area |
                ACirculo of area;

fun eval (RConst r) = r |
    eval (AQuadrado (e1)) = (eval e1) * (eval e1) |
    eval (ARetangulo (e1, e2)) = (eval e1) * (eval e2) |
    eval (ACirculo (e1)) = 3.14 * (eval e1) * (eval e1);

val e1 = ACirculo(RConst 2.0);
eval e1;

val e2 = AQuadrado (RConst 3.0);
eval e2;

val e3 = ARetangulo (RConst 6.0, RConst 9.0);
eval e3;

(* Exercicio 1.3 *)

datatype perimetro = RConst of real |
                     PQuadrado of perimetro |
                     PRetangulo of perimetro * perimetro |
                     PCirculo of perimetro |
                     PTriangulo of perimetro * perimetro * perimetro;

fun eval (RConst r) = r |
    eval (PQuadrado (e1)) = 4.0 * (eval e1) |
    eval (PRetangulo (e1, e2)) = (2.0 * (eval e1)) + (2.0 * (eval e2)) |
    eval (PCirculo (e1)) = 2.0 * 3.14 * (eval e1) |
    eval (PTriangulo (e1, e2, e3)) = (eval e1) + (eval e2) + (eval e3); 

val p1 = PQuadrado(RConst 4.0);
eval p1;

val p2 = PRetangulo(RConst 4.0, RConst 2.0);
eval p2;

val p3 = PCirculo(RConst 2.0);
eval p3;

val p4 = PTriangulo(RConst 3.0, RConst 2.0, RConst 10.0);
eval p4;

(* Exercicio 1.4 *)

datatype UnOp = Not;

datatype BinOp = Add | Sub | Mul | Or | Eq | Gt;

datatype Sexpr = IConst of int |
                 Op1 of UnOp * Sexpr |
                 Op2 of BinOp * Sexpr * Sexpr;

fun simplify (IConst i) = IConst i |
    simplify (Op2 (Add, IConst 0, e)) = (simplify e)|
    simplify (Op2 (Add, e, IConst 0)) = (simplify e) |
    simplify (Op2 (Sub, e, IConst 0)) = (simplify e) |
    simplify (Op2 (Mul, IConst 1, e)) = (simplify e) |
    simplify (Op2 (Mul, e, IConst 1)) = (simplify e) |
    simplify (Op2 (Mul, IConst 0, e)) = IConst 0 |
    simplify (Op2 (Mul, e, IConst 0)) = IConst 0 |
    simplify (Op1 (Not, Op1 (Not, e))) = (simplify e) |
    simplify (Op1 (Op, e)) = (Op1 (Op, (simplify e))) |
    simplify (Op2 (Op, e1, e2)) = 
        if Op = Or andalso (simplify e1) = (simplify e2) then (simplify e1) else
        if Op = Sub andalso (simplify e1) = (simplify e2) then IConst 0 else
        if (simplify e1) = e1 andalso (simplify e2) = e2 then Op2(Op,(simplify e1), (simplify e2)) else (simplify(Op2(Op, (simplify e1), (simplify e2))));

simplify (Op2(Mul, Op2(Add, IConst 1, IConst 0), Op2(Add, IConst 9, IConst 0)));
simplify Op2;

(* ------------------------------------------------------------------------------------- *)

(* Exercicio 2.1 *)

z := 1;
i := 0;
while (i < m) do (z := z * n; i := i + 1)

(* Exercicio 2.2 *)

B[¬(x = 1)]s = B[(x = 1)]s
             = A[x]s = A[1]s
             = sx = N[1]
             = 3 = 1 = ff
             B[¬(ff)] = tt

(* ------------------------------------------------------------------------------------------- *)

(* Exercicio 3.3 *)

fun count_main x =
 let
  fun count y =
    if x < y then [] else y::count(y + 1)
 in
  count 1
 end;

count_main 5;

(* Exercicio 3.4 *)

fun pow x =
 let
  fun calculePow y =
    y * y
 in
  calculePow x
 end;

pow 5;

(* Exercicio 3.5 *)

fun good_max (xs: int list) =
  if null xs then 0
  else if null (tl xs) then hd xs
  else
    let
      val max = good_max(tl xs)
    in
      if hd xs > max then hd xs
      else max
    end;

(* Exercicios 3.6 *)

fun split (xs : int list) = 
    let
        fun split_1 (head::tail) =
            if null tail then [head]
            else if (null (tl tail)) then head::[]
            else head::(split_1(tl tail))
    in 
        if null xs then ([], [])
        else if (null (tl xs)) then (xs, [])
        else (split_1 xs, split_1 (tl xs))
    end;

split([]);
split([1]);
split([1,2]);
split([1,4,3]);
split([1,4,3,9]);

(* Exercicio 3.7 *)

fun expr () =
  let
    val x = 1
  in
    (let val x = 2 in x + 1 end) + (let val y = x + 2 in y + 1 end)
  end