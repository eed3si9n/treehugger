
Object Definitions
==================

Object definitions are written using `OBJECTDEF(...)`:


```scala mdoc
import treehugger.forest._, definitions._, treehuggerDSL._

val tree = OBJECTDEF("Main") withParents("App") := BLOCK(
  LIT(0)
)

treeToString(tree)
```

### Case object definitions

Case object definitions are written using `CASEOBJECTDEF(...)`:

```scala mdoc
val tree2 = (CASEOBJECTDEF("C"): Tree)

treeToString(tree2)
```
