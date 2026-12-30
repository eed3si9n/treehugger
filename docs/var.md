
Variables
=========

### Abstract variable declarations

Abstract variable declarations are written using `VAR(...)`:

```scala mdoc
import treehugger.forest._, definitions._, treehuggerDSL._

val tree = (VAR("foo", IntClass): Tree)

treeToString(tree)
```

or in general:

```scala
VAR(sym|"x", typ|"C").tree
```

### Variable definitions

Value definitions are written as:

```scala mdoc
val tree2 = VAR("foo", IntClass) := LIT(0)

treeToString(tree2)
```

as a special form of initializing the variable with the default value of the type, `WILDCARD` can be used as follows:

```scala mdoc
val tree3 = VAR("foo", IntClass) := WILDCARD

treeToString(tree3)
```
