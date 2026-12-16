Locations in toplevel output count columns from the start of the phrase,
as the OCaml toplevel does.

```ocaml
# 1 + "42";;
Line 1, characters 4-8:
...
```

```ocaml
# let x =
  1 + "42";;
Line 2, characters 6-10:
...
```

```ocaml
# assert false;;
Exception: Assert_failure ("//toplevel//", 1, 0).
```
