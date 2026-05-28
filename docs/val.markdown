
Values
======

### Abstract value declarations

Abstract value declarations are written by wrapping the name and the type with `VAL(...)`:

```scala mdoc
import treehugger.forest._, definitions._, treehuggerDSL._

val tree = (VAL("foo", IntClass): Tree)

treeToString(tree)
```

or in general:

```scala
VAL(sym|"x", typ|"C").tree
```

where `sym` is a symbol and `typ` is a type of the value. In the above code, `sym|"x"` denotes that either a symbol or `String` is accepted as the name of the value, and `type|"C"` denotes that either a type or `String` is accepted as the type of the value.

Calling `tree` method creates a `Tree` without a right-hand side (rhs) expression. Because there's an implicit conversion, forcing `VAL(...)` as a `Tree` automatically calls `tree` method.

### Value definitions

Value definitions are written by appending right-hand side tree after `:=` as follows:

```scala mdoc
val tree2 = VAL("foo", IntClass) := LIT(0)

treeToString(tree2)
```

Like Scala, the type annotation can be omitted when rhs is provided:

```scala mdoc
val tree3 = VAL("foo") := LIT(0)

treeToString(tree3)
```

In addition, a symbol could be used to define a value instead of using `String` names.

```scala mdoc
object sym {
  val foo = RootClass.newValue("foo")
}

val tree4 = VAL(sym.foo) := LIT(0)

treeToString(tree4)
```

For a larger code base, using symbols makes the code more readable.

The general form of constant value definitions are:

```scala
VAL(sym|"x", [typ]) := rhs
```

### Lazy values

Lazy value declarations are written using `LAZYVAL(...)`:

```scala mdoc
val tree5 = (LAZYVAL("foo", IntClass): Tree)

treeToString(tree5)
```

and lazy value definitions are written as:

```scala mdoc
val tree6 = LAZYVAL("foo", IntClass) := LIT(0)

treeToString(tree6)
```

### Final values

Final value definitions are written by appending `withFlags(...)` after `VAL(...)`:

```scala mdoc
val tree7 = VAL("foo", IntClass) withFlags(Flags.FINAL) := LIT(0)

treeToString(tree7)
```

### Pattern values

There is another form of value definitions called pattern values, but it will be discussed later.
