
Traits
======

Traits are defined using `TRAITDEF(...)`:

```scala mdoc:silent
import treehugger.forest._, definitions._, treehuggerDSL._

val tree = TRAITDEF("Philosophical") := BLOCK(
  PROC("philosophize") := BLOCK(
    LIT(0)
  )
)

val tree2 = (CLASSDEF("Animal"): Tree)

val tree3 = (TRAITDEF("HasLegs"): Tree)

val tree4 = (CLASSDEF("Frog")
    withParents("Animal", "HasLegs", "Philosophical") := BLOCK(
  DEF(Any_toString) withFlags(Flags.OVERRIDE) := LIT("green")
))
```

These print as:

```scala mdoc
treeToString(tree)

treeToString(tree2)

treeToString(tree3)

treeToString(tree4)
```
