datatype 'a list
  = Empty
  | Cons of 'a * 'a list;

datatype bacon_or_index
  = Bacon
  | Index of int;

fun is_bacon(Bacon)
  = true
  | is_bacon(Index(n))
  = false;

(* Defining an exception to handle this feels like a cop
* out, but ok *)
exception No_bacon of int;

fun where_is(Empty)
  = raise No_bacon(0)
  | where_is(Cons(head, tail))
  = if is_bacon(head)
    then 1
    else 1 + where_is(tail);

(* We just need another function to count the depth *)
fun where_is_bacon(list)
  = count_depth(list, 1)
and count_depth(Empty, _)
  = 0
  | count_depth(Cons(head, tail), depth)
  = if is_bacon(head)
    then depth
    else count_depth(tail, depth+1);

exception Out_of_range
fun item_at(_, Empty)
  = raise Out_of_range
  | item_at(i, Cons(head, tail))
  = if (i = 1)
    then head
    else item_at(i-1, tail);

(* find searches for Bacon within a bacon_or_index list
* by looking at the ith item in the list. If it's Bacon,
* it returns the index. If it's an Index, it searches again,
* this time using that index. If the list is empty, it
* raises an Out_of_range exception. *)
fun find(i, l)
  = check(i, l, item_at(i, l))
and check(i, l, Bacon)
  = i
  | check(_, l, Index(n))
  = find(n, l);
