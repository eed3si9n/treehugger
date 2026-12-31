
Classes
=======

### Class definitions

Class definitions are written using `CLASSDEF(...)`:

```scala mdoc
import treehugger.forest._, definitions._, treehuggerDSL._

val tree = (CLASSDEF("C"): Tree)

treeToString(tree)

val tree2 = CLASSDEF("C") := BLOCK(
  VAL("x") := LIT(0)
)

treeToString(tree2)
```

The general form of the first example is:

```scala
CLASSDEF(sym|"C").empty
```

As with value and function names, `CLASSDEF` can accept either a symbol or a `String`.

### Constructor parameters

Primary constructor parameters are written using `withParams(...)` similar to function definitions. Except, it could use `VAL(...)` and `VAR(...)` in addition to `PARAM(...)`:

```scala mdoc
val tree3 = (CLASSDEF("C")
  withParams(PARAM("x", IntClass),
    VAL("y", StringClass),
    VAR("z", TYPE_LIST(StringClass))) := BLOCK(
  DEF("hi") := LIT("hi") 
))

treeToString(tree3)
```

### Constructor definitions

Auxiliary constructors are defined using `DEFTHIS := BLOCK(stat, ...)`. Optionally, `DEFTHIS` may take `withParams(...)`:

```scala mdoc
val tree4 = (CLASSDEF("C")
  withParams(PARAM("s", StringClass)) := BLOCK(
  DEFTHIS withParams(PARAM("x", IntClass)) := BLOCK(
    THIS APPLY(REF("x") TOSTRING)
  )
))

treeToString(tree4)
```

### Extending classes

To define classes by extending super classes use `withParents(tree|typ|"T")`:

```console
scala> val tree5 = CLASSDEF("C") withParents("B") := BLOCK(
  DEF("x") := LIT(0)
)
scala> treeToString(tree5)
```

### Self type annotations

To define self type annotations use `withSelf(sym|"self", [typ1, ...])`:

```scala mdoc
val tree6 = CLASSDEF("C") withSelf("self", "T1", "T2") := BLOCK(
  VAL("x") := REF("self")
)

treeToString(tree6)
```

### Early denifitions

To define field values before supertype constructor is called add early definitions using `withEarlyDefs(tree, ...)`:

```scala mdoc
val tree7 = CLASSDEF("C") withEarlyDefs(
  VAL("name") := LIT("Bob")
) withParents("B") := BLOCK(
  LIT(0)
)

treeToString(tree7)
```
