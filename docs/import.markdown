
Import Clauses
==============

Import clauses are written using `IMPORT(...)`. Optionally, import selectors may be specified:

```scala mdoc:silent
import treehugger.forest._, definitions._, treehuggerDSL._
val tree  = IMPORT(MutablePackage)
val tree2 = IMPORT("scala.collection.mutable")
val tree3 = IMPORT(MutablePackage, "_")
val tree4 = IMPORT(MutablePackage, "Map", "Set")
val tree5 = IMPORT(MutablePackage, RENAME("Map") ==> "MutableMap")
```

The above examples print as:

```scala mdoc
treeToString(tree)

treeToString(tree2)

treeToString(tree3)

treeToString(tree4)

treeToString(tree5)
```

In general:

```scala
IMPORT(sym|"x.y.z", ["X" | RENAME("X") ==> "Y"]*)
```

The only odd thing is `==>` operator used for `RENAME(...)`. Because `=>` is already taken by Scala, treehugger DSL uses `==>` instead.
