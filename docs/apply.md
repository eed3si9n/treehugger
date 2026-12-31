
Function Applications
=====================

There are two ways to write function applications. The first way is calling `APPLY(arg, ...)` on a symbol or a tree. Here, `arg` denotes a `Tree`:

```scala mdoc:silent
import treehugger.forest._, definitions._, treehuggerDSL._
val tree = Predef_println APPLY LIT("Hello, world!")
```

```scala mdoc
treeToString(tree)
```


```scala mdoc:silent
val tree2 = (REF("x") DOT "y") APPLY (LIT(0), LIT(1))
```

```scala mdoc
treeToString(tree2)
```

### Function application on selections

The second way is to apply `arg, ...` on intermediate structure returned by `DOT(sym|"y")`:

```scala mdoc:silent
val tree3 = (REF("x") DOT "y")(LIT(0), LIT(1))
```

```scala mdoc
treeToString(tree3)
```

### Sequence arguments

To pass sequence into a vararg parameter, use `SEQARG(arg)`:

```scala mdoc:silent
val tree4 = THIS APPLY (SEQARG(REF("list")))
```

```scala mdoc
treeToString(tree4)
```

### Named arguments

To pass named arguments into a function, specify the parameter using `REF(sym|"x")` as follows:

```scala mdoc:silent
val tree5 = REF("put") APPLY (REF("x") := LIT(0))
```

```scala mdoc
treeToString(tree5)
```

### Partially applied functions

Partially applied functions are written by calling `APPLY` with `PARTIALLY`:

```scala mdoc:silent
val tree6 = REF("put") APPLY PARTIALLY
```

```scala mdoc
treeToString(tree6)
```

Note this is different from `APPLY`ing `WILDCARD` since `PARTIALLY` applies to the entire parameter list.
