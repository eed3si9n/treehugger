
Polymorphic Classes
===================

Polymorphic classes are defined using `withTypeParams(...)`:

```scala mdoc:silent
import treehugger.forest._, definitions._, treehuggerDSL._

val tree = (CLASSDEF("Queue") withTypeParams(TYPEVAR("A"))
  withParams(VAL("leading", "A"), VAL("trailing", "A")): Tree)
```

```scala mdoc
treeToString(tree)
```
