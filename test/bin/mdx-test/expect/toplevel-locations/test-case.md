Locations in toplevel output count columns from the start of the phrase,
as the OCaml toplevel does.

```ocaml
# 1 + "42";;
Line 1, characters 5-9:
...
```

```ocaml
# let x =
  1 + "42";;
Line 2, characters 7-11:
...
```

```ocaml
# assert false;;
Exception: Assert_failure ("//toplevel//", 1, 1).
```
