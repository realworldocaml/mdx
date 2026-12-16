`#show` and its variants print what the OCaml toplevel prints.

```ocaml version>=4.13
# type colour = Red | Green;;
type colour = Red | Green
# #show colour;;
type colour = Red | Green
# #show_type colour;;
type colour = Red | Green
# type 'a tree = Leaf | Node of 'a tree * 'a * 'a tree;;
type 'a tree = Leaf | Node of 'a tree * 'a * 'a tree
# #show tree;;
type 'a tree = Leaf | Node of 'a tree * 'a * 'a tree
# module M = struct let x = 1 end;;
module M : sig val x : int end
# module N = M;;
module N = M
# #show N;;
module N = M
module N : sig val x : int end
# #show_val List.length;;
val length : 'a list -> int
# exception Oops of int;;
exception Oops of int
# #show Oops;;
exception Oops of int
# module type S = sig val y : bool end;;
module type S = sig val y : bool end
# #show S;;
module type S = sig val y : bool end
```

```ocaml version>=4.14
# class c = object method m = 1 end;;
class c : object method m : int end
# #show c;;
type c = < m : int >
class c : object method m : int end
class type c = object method m : int end
```

```ocaml version>=4.14.1
# #show Unit;;
module Unit :
  sig
    type t = unit = ()
    val equal : t -> t -> bool
    val compare : t -> t -> int
    val to_string : t -> string
  end
```
