
Instance Creation Expressions
=============================

### Constructor invocations

Instance creations are written using `NEW(path|typ|"C")`:

```scala mdoc:silent
import treehugger.forest._, definitions._, treehuggerDSL._
object sym {
  val A = RootClass.newClass("A")
}
NEW(sym.A)                   // new A
NEW("C")                     // new C
NEW(REF("B") DOT "C")        // new B.C
```

Optionally, arguments may be passed into the constructor using `NEW(path|typ|"C", arg, ...)`:

```scala mdoc
val tree = NEW("C", LIT(0), LIT(1))

treeToString(tree)
```

### Anonymous classes

Anonymous classes are created by passing `ANONDEF(parent|"C", ...)` into `NEW(...)`:

```scala mdoc:silent
val tree2 = NEW(ANONDEF() := BLOCK(
  DEF("name") := LIT("Robert")
))
val tree3 = NEW(ANONDEF("C") := BLOCK(
  DEF("name") := LIT("Robert")
))
val tree4 = NEW(ANONDEF("C") withEarlyDefs(
  VAL("name") := LIT("Robert")
))
```

These examples print as:

```scala mdoc
treeToString(tree2)

treeToString(tree3)

treeToString(tree4)
```
