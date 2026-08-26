datatype 'a list
  = Empty
  | Cons of 'a * 'a list;

datatype orapl
  = Orange
  | Apple;

fun eq_orapl(Orange, Orange)
  = true
  | eq_orapl(Apple, Apple)
  = true
  | eq_orapl(one, another)
  = false;

fun subst_orapl(new, old, Empty)
  = Empty
  | subst_orapl(new, old, Cons(head, tail))
  = if eq_orapl(old, head)
    then Cons(new, subst_orapl(new, old, tail))
    else Cons(head, subst_orapl(new, old, tail));

fun subst(rel, new, old, Empty)
  = Empty
  | subst(rel, new, old, Cons(head, tail))
  = if rel(old, head)
    then Cons(new, subst(rel, new, old, tail))
    else Cons(head, subst(rel, new, old, tail));

(* Not in the book *)
fun map(f, Empty)
  = Empty
  | map(f, Cons(head, tail))
  = Cons(f(head), map(f, tail));

fun in_range((bottom, top), n)
  = (n > bottom andalso n < top);

fun subst_pred(pred, new, Empty)
  = Empty
  | subst_pred(pred, new, Cons(head, tail))
  = if pred(head)
    then Cons(new, subst_pred(pred, new, tail))
    else Cons(head, subst_pred(pred, new, tail));

subst_pred(fn(n) => n = 15, 10, Cons(15,Cons(2,Empty)));

(* Currying! *)
fun in_range_c(small, large)(x)
  = small < x andalso x < large;

in_range_c(10, 20)(15);

(* Cool that you can pattern match to such an extent *)
fun subst_c(pred)(new, Empty)
  = Empty
  | subst_c(pred)(new, Cons(head, tail))
  = if pred(head)
    then Cons(new, subst_c(pred)(new, tail))
    else Cons(head, subst_c(pred)(new, tail));

(* We need to simplify... *)
fun combine_longer(Empty, Empty)
  = Empty
  | combine_longer(Empty, Cons(b, l2))
  = Cons(b, l2)
  | combine_longer(Cons(a, l1), Empty)
  = Cons(a, l1)
  | combine_longer(Cons(a, l1), Cons(b, l2))
  = Cons(a, combine_longer(l1, Cons(b, l2)));

(* To simplify, we need to make sure every case is covered but in fewer
* patterns. I couldn't figure out how to do it, so here's what the book
* had: *)
fun combine(Empty, l2)
  = l2
  | combine(Cons(a, l1), l2)
  = Cons(a, combine(l1, l2));
(* The first case covers the first two cases in the original function and the
* last case covers the last two. It works because l2 is either Empty (the
* first case), or a list (the second case). The third case is covered in the
* second one in the new function because, once again, l2 can be a list or Empty. *)

(* combine_c is a function that takes a list and returns a function that takes a
* list and returns the combination of both lists *)
fun combine_c(Empty)(l2)
  = l2
  | combine_c(Cons(a, l1))(l2)
  = Cons(a, combine_c(l1)(l2));
