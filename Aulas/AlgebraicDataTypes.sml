datatype day = M | Tu | W | Th | F | Sa | Su;
val a = M;
M;

fun isWeekend x = x = Sa orelse x = Su;
isWeekend a;
isWeekend Tu;
isWeekend Sa;

datatype element = I of int | F of real;
I;
F;
val a = I 2;
val b = F 0.0;

fun getReal (F x) = x
  | getReal (I x) = real x;
getReal b;
getReal a;

(* Definindo a algebra booleana *)

datatype Proposition = 
         True
       | False  
       | Not of Proposition
       | And of Proposition * Proposition
       | Or of Proposition * Proposition;
val prop0 = True;
val prop1 = Not prop0;
val prop2 = Or (prop0, prop1);
val prop3 = And (prop0, prop1);

fun eval True = true
  | eval False = false
  | eval (Not x) = not (eval x)
  | eval (And (x, y)) = (eval x) andalso (eval y)
  | eval (Or (x, y)) = (eval x) orelse (eval y);
eval prop0;
eval prop1;
eval prop2;
eval prop3;

(* Definindo uma arvore binaria com:
   - nos internos rotulados com valores inteiros
   - folhas nao rotulados 
*)

datatype btree = 
         Leaf 
       | Node of (btree * int * btree);  
val e = Leaf;
val t3 = Node(e, 3, e);
val t5 = Node (e, 5, e);
val t9 = Node(t3, 9, t5);
val t4 = Node(t9, 4, e);

(*

      (4)
      / \
    (9) ()
    / \
   /   \
 (3)   (5)
 / \   / \
() () () ()

*)

fun newTree n = Node (Leaf, n, Leaf);
newTree 10;

fun rootValue (Node (_, v, _)) = v;
rootValue t4;

fun leftChild (Node (t, _, _)) = t;
leftChild t4;

fun occurs n Leaf = false
  | occurs n (Node (t1, m, t2)) =
    n = m orelse (occurs n t1) orelse (occurs n t2);
occurs 3 t4;
occurs 6 t4;

(* 
  Como fazer uma funcao que insere um inteiro n em algum t
   em que todos os nos da esqueda tenham um valor menor ou igual 
*)

fun insert n (Leaf) = newTree n
  | insert n (Node (t1, m, t2)) =
    if (n < m) then
        Node (insert n t1, m, t2)
    else
        Node (t1, m, insert n t2);

val s = Node (Leaf, 3, Node (Leaf, 6, Leaf));  

(*

  (3)
 /   \
()   (6)
    /   \
   ()   ()

*)

insert 4 s;

(*

  (3)
 /   \
()   (6)
    /   \
  (4)   ()
 /   \
()   ()

*)

