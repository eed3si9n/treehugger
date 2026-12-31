
Type members
============

### Abstract type declarations

Abstract type declarations are written using `TYPEVAR(sym|"T")`. Optionally, lower bounds and higher bounds can be specified:


```scala mdoc
import treehugger.forest._, definitions._, treehuggerDSL._

val tree = (TYPEVAR("T"): Tree)

treeToString(tree)

val tree2 = (TYPEVAR("T") LOWER(IntClass): Tree)

treeToString(tree2)

object sym {
  val T = RootClass.newAliasType("T")
  val A = RootClass.newAliasType("A")
  val B = RootClass.newAliasType("B")
}

val tree3 = (TYPEVAR(sym.T) UPPER(ComparableClass TYPE_OF sym.T): Tree)

treeToString(tree3)
```

or in general:

```scala
(TYPEVAR(sym|"T") [LOWER(lo|"C")] [UPPER(hi|"D")]).tree
```

where `lo` denotes an optional lower bound type and `hi` upper bound type.

### Type alias definitions

Type alias definitions are written by appending `:=` and right-hand side `Type`. The alias may accompany type parameters given by `withTypeParams(TYPEVAR(...), ...)`:

```scala mdoc
val tree4 = TYPEVAR("IntList") := TYPE_LIST(IntClass)

treeToString(tree4)

val tree5 = TYPEVAR("Two") withTypeParams(TYPEVAR(sym.A)) := TYPE_TUPLE(sym.A, sym.A)

treeToString(tree5)
```

or in general:

```scala
TYPEVAR(sym|"T") [withTypeParams(TYPEVAR(typ1), ...)] := typ2
```

### Variance annotations

Variance annotations for the type parameters are set using `COVARIANT(...)` and `CONTRAVARIANT(...)`:

```scala mdoc
val A = RootClass.newTypeParameter("A")

val tree6 = (TYPEVAR("M") withTypeParams(TYPEVAR(COVARIANT(A))): Tree)

val tree7 = (TYPEVAR("M") withTypeParams(TYPEVAR(CONTRAVARIANT(A))): Tree)
```

The above examples print as:

```scala mdoc
treeToString(tree6)

treeToString(tree7)
```
