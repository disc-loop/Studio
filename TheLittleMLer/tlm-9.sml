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
fun count_depth(Empty, found, depth)
  = if found
    then depth
    else 0
  | count_depth(Cons(head, tail), found, depth)
  = if is_bacon(head)
    then count_depth(Empty, true, depth+1)
    else count_depth(tail, false, depth+1);

fun where_is_bacon(list)
  = count_depth(list, false, 0);
