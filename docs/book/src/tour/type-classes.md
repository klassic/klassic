# Type Classes

Klassic supports type classes with method dispatch resolved by the
type checker. Higher-kinded examples work too.

## Defining a class

```klassic
typeclass Show<'a> where {
  show: ('a) => String
}
```

`'a` is a type variable. The class declares one method, `show`, of
the given signature. It can also be written like a function without a body, and
`where` may be left out, here and in instances:

```klassic
typeclass Show<'a> {
  def show(x: 'a): String
}
```

## Implementing instances

```klassic
typeclass Show<'a> where {
  show: ('a) => String
}

instance Show<Int> where {
  def show(x: Int): String = "Int: " + x
}

instance Show<Boolean> where {
  def show(b: Boolean): String = if(b) "yes" else "no"
}
```

An instance has every method of its class, and a type has at most one
instance of a class. Classes and instances can be used before the place where
they are written.

## Methods chosen by their result

A method need not take a value of the class's type. What the program does with
the result then says which instance is meant:

```klassic
typeclass Monoid<'a> where {
  zero: () => 'a
  plus: ('a, 'a) => 'a
}

instance Monoid<Int> where {
  def zero(): Int = 0
  def plus(x: Int, y: Int): Int = x + y
}

instance Monoid<String> where {
  def zero(): String = ""
  def plus(x: String, y: String): String = x + y
}

def sum(xs: List<'a>): 'a where Monoid<'a> =
  xs.foldLeft(zero(), (a, b) => plus(a, b))

println(sum([1, 2, 3]))    // 6
println(sum(["a", "b"]))   // ab

val nothing: String = zero()
```

Where nothing says it, as in `println(zero())`, the compiler asks for a type.

An instance can be for a generic type, and there can be another for a special
case of it. The more specific one is meant wherever both fit:

```klassic
typeclass Show<'a> where {
  show: ('a) => String
}

instance Show<Int> where {
  def show(x: Int): String = "Int: " + x
}

instance Show<Option<'a>> where Show<'a> {
  def show(x: Option<'a>): String = x match {
    case Some(v) => "some " + show(v)
    case None => "nothing"
  }
}

instance Show<Option<Boolean>> where {
  def show(x: Option<Boolean>): String = "a flag, perhaps"
}

println(show(Some(Some(1))))   // some some Int: 1
println(show(Some(true)))      // a flag, perhaps
```

## Constrained polymorphism

Functions can require a class constraint two ways. Both compile to
the same thing.

### Inline shorthand (preferred when single-class)

```klassic,norun
def display<Show 'a>(x: 'a): String = show(x)
```

`<Show 'a>` declares the type variable `'a` and adds a `Show<'a>`
constraint in one go. Multiple constraints stack naturally:

```klassic,norun
typeclass Eq<'a> where {
  equals: ('a, 'a) => Boolean
}

instance Eq<Int> where {
  def equals(x: Int, y: Int): Boolean = x == y
}

def show_equal<Show 'a, Eq 'a>(x: 'a, y: 'a): String =
  if(equals(x, y)) show(x) + " equals " + show(y)
  else show(x) + " not equals " + show(y)
```

Different type variables can carry their own constraints:

```klassic,norun
def pair<Show 'a, Show 'b>(x: 'a, y: 'b): String =
  show(x) + " / " + show(y)
```

### Explicit `where` clause

The longer form is still accepted (and required for multi-argument
class constraints):

```klassic,norun
def display<'a>(x: 'a): String where Show<'a> = show(x)
```

Both forms compose — you can mix inline shorthand with extra `where`
constraints if that reads better:

```klassic,norun
def both<Show 'a>(x: 'a, y: 'a): String where Eq<'a> =
  if(equals(x, y)) show(x) else show(y)
```

When the type checker sees `display(42)`, it picks `Show<Int>` from
the available instances and inlines the right `show` implementation.

## Higher-kinded constraints

Type variables of kind `* -> *` work too:

```klassic
typeclass Functor<'f> where {
  fmap: ('a) => ('b) => ('f<'a>) => 'f<'b>
}
```

You can use `instance Functor<List>` to declare how `fmap` lifts a
function over a list.

## Built-in operator classes

The arithmetic operators are themselves type-class-constrained, so you
get the same overloading for free — no `instance` declarations needed.
`+` requires `Plus` (the numeric types and `String`), while `-`, `*`,
`/`, and unary minus require `Num` (numbers only); you can write them too:
`def larger<a>(x: a, y: a): a where Num<a> = if(x > y) x else y`. An unannotated helper
therefore infers a *polymorphic* signature instead of being pinned to
`Int`:

```klassic
def add(x, y) = x + y     // (a, a) -> a  where Plus<a>
println(add(1, 2))        // 3
println(add(1.0, 2.0))    // 3.0
println(add("a", "b"))    // ab

def diff(x, y) = x - y    // Num<a> — numbers only
println(diff(10, 3))      // 7
```

An operand the class doesn't cover is a compile-time error, exactly like
a missing user instance:

```klassic,norun
def add(x, y) = x + y
add(true, false)          // missing instance for Plus<Boolean>

def diff(x, y) = x - y
diff("a", "b")            // missing instance for Num<String>
```

A still-unconstrained operator variable — plain `1 + 2`, say — defaults
to `Int`, so existing integer code is unaffected.

## When to reach for type classes

- You want one name (`show`, `fmap`, `eq`) to resolve differently
  depending on the type at the call site.
- You want compile-time errors when a type lacks an instance.
- Records with fixed fields are simpler — only escalate to type
  classes when overloading really helps.
