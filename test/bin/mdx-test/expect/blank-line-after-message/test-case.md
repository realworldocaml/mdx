A message in one phrase does not change how later phrases are printed.

```ocaml
module F : sig
  val x : unit [@@ocaml.deprecated "Hmm"]
end = struct
  let x = ()
end

let x = F.x
```

```ocaml version>=5.1
# print_endline "foo";;
foo

- : unit = ()
# undefined;;
...
Error: Unbound value undefined
# print_endline "after";;
after

- : unit = ()
```

```ocaml version<5.1
# print_endline "foo";;
foo
- : unit = ()
# undefined;;
...
Error: Unbound value undefined
# print_endline "after";;
after
- : unit = ()
```

A phrase's own messages stay separated from its result:

```ocaml version>=5.1
# let f () = let y = 1 in ();;
...
Warning 26 [unused-var]: unused variable y.

val f : unit -> unit = <fun>
```

```ocaml version<5.1
# let f () = let y = 1 in ();;
...
val f : unit -> unit = <fun>
```
