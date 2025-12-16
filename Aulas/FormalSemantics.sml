(*

L_1    =>   L_2
expr (eval) SML => ?

expr := IConst of int | Plus of expr * expr | Minus of expr * expr

big-steps semantics:

e1 -> v1   e2 -> (avaliar) v2  (premissas)
------------------------------------------ evPlus (nome da regra)
Plus(e1, e2) -> v1 + (soma aritmetica) v2 (conclusao)

e1 -> v1   e2 -> v2
------------------------- evMinus
Minus(e1, e2) -> v1 - v2


-------------- evIConst
IConst n -> n

(-----------------------------------------------------)
small-steps semantic:

e1 -> v1
------------------------------- evMinus1
Minus(e1, e2) -> Minus(v1, e2)

e2 -> v2
------------------------------ evMinus1
Minus(e1, e2) -> Minus(e1, v2)

------------------------- evMinusV
Minus(v1, v2) -> v1 - v2


DERIVATION TREE (ARVORE DE DERIVACAO)

c == IConst
                       (folha)          (folha)
                      -------evIConst   -------evIConst
   (folha)            c3 -> 3           c2 -> 2 
-------evIConst       ----------------------------------evMinus
c 0 -> 0              Minus(c3, c2) -> 3 - 2 = 1
---------------------------------------------------------------evPlus
Plus (c 0, Minus (c3, c2)) -> 0 + 1 = 1
           (raiz)


e1 -> v1   e2 -> v2
-------------------evAND
AND(e1, e2) -> v1 AND v2

e1 -> v1  e2 -> v2 
------------------evOR
OR(e1, e2) -> e1 OR e2

-------------evBConst
BConst b -> b

e -> v
------evNot
Not(e) -> ~v

c -> true  e1 -> v1  (*e2 -> v2*)
-----------------------------evITET
ITE(c, e1, e2) -> v1

c -> false  e2 -> v2
---------------------evITEF
ITE(c, e1, e2) -> v2

Proving Program Equivalence:

P1 === P2 
P1 -> V se e somente se P2 -> V

ITE(be, e1, e2) === ITE (Not(be), e2, e1)
     (P1)                      (P2)


Prova por casos

be -> T, be -> F
    
case 1: be -> true
    be -> T  e1 -> V
    ----------------evITET
    P1 -> V

    be -> T
    -------evNot
    Not(be) -> F       e1 -> V
    --------------------------evITEF
    P2 -> V

case 2:
    be -> F  e2 -> V
    ----------------evITET
    P1 -> V

    be -> F
    -------evNot
    Not(be) -> T       e2 -> V
    --------------------------evITEF
    P2 -> V

*) 

(*

-> lambda-calculus:

lambda-expressions:

    - x (variavel)

    - lambda x . x (abstracao - "funcao")

    - (lambda x . x) y (aplicacao - "computacao")
      (funcao)       (parametro)

gramatica para lambda-expressions:

    <expr> ::= <name> |
               (lambda <name> . <expr>) |
               (<expr> <expr>)

reduções:

    - beta-reduction:
        (lambda x . x) y =>   x[x := y] => y
        (identidade)     beta 
        
    - alfa-reduction (conversao):
        (lambda x . x) =>   (lambda y . y)
                       alfa
    
    (ambas sao implementadas com substituição que evita captura)

    !! algumas renomeaçoes são ilegais
        lambda x . (lambda y . y x) =>           lambda x . (lambda y . y x)[x := y] => lambda y. (lambda y . y y)
                                    alfa(x := y)
*)

val y = 1;

fun f1 x = x + y;
fun f2 z = z + y;
fun f3 y = y + y;

f1 5;
f2 5;
f3 5;

(*

variaveis livres ou variaveis ligadas:

    lambda w . z (livre) w (ligada)

substituição que evita captura:

    (lambda y . y x)[x := y]
            | |
             V alfa
    (lambda z . z x)[x := y]  
    
Numeros de church (codificando aritmetica com calculo-lambda):  

    - zero = lambda s . lambda t . t
    - one = lambda s . lambda t . s t
    - two = lambda s . lambda t . s (s t)
    ...

    - sucessor = lambda n . lambda s . lambda t . s (n s t)

        sucessor zero = 
        (lambda n . lambda s . lambda t . s (n s t)) (lambda s . lambda t. t)
                           | |
                            V alfa
        (lambda n . lambda x . lambda y . x (n x y))
                           | |
                            V beta
        (lambda x . lambda y . x (lambda s . lambda t . t) x y) 
                           | |
                            V *beta
            (lambda x . lambda y . x y)
                     (one)
        

*)