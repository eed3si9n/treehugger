
Blocks
======

Blocks are written using `BLOCK(tree, ...)`:

```scala mdoc
import treehugger.forest._, definitions._, treehuggerDSL._

val tree = BLOCK(
  VAL("x") := LIT(0),
  REF("x")
)

treeToString(tree)
```
