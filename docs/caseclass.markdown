
Case Classes
============

Case classes are defined using `CASECLASSDEF(...)`:

```scala mdoc
import treehugger.forest._, definitions._, treehuggerDSL._

object sym {
  val Expr = RootClass.newClass("Expr")
  val Var  = RootClass.newClass("Var")
}

val tree = (CLASSDEF(sym.Expr) withFlags(Flags.SEALED, Flags.ABSTRACT): Tree)

treeToString(tree)

val tree2 = (CASECLASSDEF(sym.Var)
  withParams(PARAM("name", StringClass)) withParents(sym.Expr): Tree)

treeToString(tree2)
```
