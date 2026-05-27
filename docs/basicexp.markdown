
Basic Expressions
=================

### Literals

As we've seen earlier, literals are written as follows:


```scala mdoc
import treehugger.forest._, definitions._, treehuggerDSL._

LIT(1)                       // 1
LIT(1L)                      // 1L
LIT(1.23)                    // 1.23
LIT(1.23F)                   // 1.23F
LIT('H')                     // 'H'
LIT("H")                     // "H"
LIT('Sym)                    // 'Sym
TRUE                         // true
FALSE                        // false
NULL                         // null
UNIT                         // ()
```

### Simple Names

Simple names are written using `REF(sym|"x")` to refer to values and methods that immediately available in the current scope:

```scala mdoc
object sym {
  val x = RootClass.newValue("x")
  val y = RootClass.newValue("y")
  val Address = RootClass.newClass("Address")
}

REF("x")                     // x

REF(sym.x)                   // x
```

### Selection

To refer to other values and methods, selections are written by calling `DOT(sym|"y")` either on a symbol or on a `REF(sym|"x")`. This returns an intermediate structure that can turn into a `Tree` by calling `tree` method or by implicit conversion:

```scala mdoc
(sym.x DOT sym.y).tree       // x.y

(sym.x DOT "y": Tree)        // x.y

(REF("x") DOT "y": Tree)     // x.y

val tree = (REF("x") DOT "y").tree

treeToString(tree)
```

### This

References to `this` are written using `THIS` or `THIS(sym|"C")`:

```scala mdoc
THIS                         // this

val tree2 = THIS(sym.Address)

treeToString(tree2)
```

### Super

References to `super` are written using `SUPER` or `SUPER(sym|"C")`. This also returns an intermediate structure that can turn into a `Tree` by calling `tree` method or via implicit conversion:

```scala mdoc
SUPER.tree                   // super

(SUPER("C"): Tree)           // C.super
```

To add type parameter to `super`, call `APPLYTYPE(sym|"T")`:

```scala mdoc
val tree3 = SUPER APPLYTYPE "T"

treeToString(tree3)
```
