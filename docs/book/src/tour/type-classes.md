# Type Classes

A type class names an operation and tells the compiler which types determine
its implementation. Read the parameters of `display` from left to right.
`A` is a type chosen by the caller. `using Show<A>` says that the caller
must supply a type for which the compiler can select a `Show` instance.

```klassic
typeclass Show<A> {
  def show(value: A): String
}

instance Show<Int> {
  def show(value: Int): String = "item #{value}"
}

def display<A, using Show<A>>(value: A): String = show(value)
println(display(42))
```

The declaration binds the type parameter. Capitalization is a convention.
Use short names such as `A` and `B` for interchangeable types, and names
such as `Key` and `Value` when the two roles differ. Write the parameters
first, then a comma and one `using` followed by all the constraints. Their
order is immaterial. Resource management still uses `using (...) { ... }`.

## Generic instances and extensions

```klassic,norun
instance<A, using Show<A>> Show<Option<A>> {
  def show(value: Option<A>): String = value match {
    case Some(x) => show(x)
    case None => "none"
  }
}

extension<A, using Show<A>>(this: List<A>) {
  def showFirst(): String = show(head(this))
  def convertAll<B, using Convert<A, B>>(): List<B> =
    this.map((x) => convert(x))
}
```

The extension binds `A`. Only `convertAll` needs `B` and the conversion.
Similarly, put a constraint on a record or enum only when every use of
that type needs it. Both constructing a `Box<Int>` and naming it in a
signature require `Show<Int>` for `record Box<A, using Show<A>> { value: A }`.

## Choosing an implementation

```klassic
typeclass Convert<From, To> {
  def convert(value: From): To
}

instance Convert<Int, String> {
  def convert(value: Int): String = "item #{value}"
}
instance Convert<Int, Double> {
  def convert(value: Int): Double = 2.5
}

def change<A, B, using Convert<A, B>>(value: A): B = convert(value)
val text: String = change(42)
println(text)
println(convert<Int, Double>(42))
```

The result annotation selects the string conversion. The second call
supplies both types explicitly. A bare `convert(42)` leaves two choices.
The compiler reports the candidates and asks for a type.

The most specific applicable instance wins. A `Show<List<Byte>>` takes
precedence over a generic `Show<List<A>>`. Neither `Foo<A, Int>` nor
`Foo<String, B>` is more specific at `Foo<String, Int>`. That use is
ambiguous regardless of import or declaration order.

## Associated types

Use an associated type when choosing the argument types determines a
single result. Each instance defines every associated type once.

```klassic
typeclass Add<Left, Right> {
  type Output
  def add(x: Left, y: Right): Output
}
instance Add<Int, Double> {
  type Output = Double
  def add(x: Int, y: Double): Double = double(x) + y
}

def plus<A, B, using Add<A, B>>(x: A, y: B): Add<A, B>.Output = add(x, y)
println(plus(2, 0.5))
```

## Requiring a particular associated type

To return a square with the same type as its input, require the result of
multiplication to be that type. A prerequisite can carry the same guarantee.

```klassic
typeclass Mul<Left, Right> {
  type Output
  def mul(left: Left, right: Right): Output
}

instance Mul<Int, Int> {
  type Output = Int
  def mul(left: Int, right: Int): Int = left * right
}

def square<A, using Mul<A, A, Output = A>>(x: A): A = mul(x, x)

typeclass Numeric<A, using Mul<A, A, Output = A>> {}
instance Numeric<Int> {}

def viaNumeric<A, using Numeric<A>>(x: A): A = mul(x, x)
println(square(5))
println(viaNumeric(6))
```

The compiler selects the instance for the two operands, then checks
`Output = A`. An instance whose output differs cannot be used for this
call. The equality never adds a third operand or selects an alternative
instance. Put named equalities after the positional types. For a class
with two associated types, a constraint such as
`Transform<A, Output = A, Items = List<A>>` checks both.

## Prerequisites and type constructors

A class can require another class. Every `Ord<A>` instance needs
`Eq<A>`, so a function constrained by `Ord<A>` can call `equal` as well.

```klassic
typeclass Eq<A> { def equal(left: A, right: A): Boolean }
typeclass Ord<A, using Eq<A>> { def before(left: A, right: A): Boolean }
def same<A, using Ord<A>>(x: A, y: A): Boolean = equal(x, y)
```

A parameter used as `F<A>` stands for a type constructor taking one
argument. The method declares its own element types.

```klassic
typeclass Functor<F> {
  def fmap<A, B>(values: F<A>, f: (A) => B): F<B>
}
instance Functor<List> {
  def fmap<A, B>(values: List<A>, f: (A) => B): List<B> = values.map(f)
}
println(fmap([1, 2], (x) => x + 1))
```

## Migration

| Earlier spelling | Recommended spelling |
| --- | --- |
| `def id<'a>(x: 'a): 'a` | `def id<A>(x: A): A` |
| `def f<Show 'a>(x: 'a): String` | `def f<A, using Show<A>>(x: A): String` |
| `def f<a>(x: a): String where Show<a>` | `def f<A, using Show<A>>(x: A): String` |
| `show: ('a) => String` | `def show(value: A): String` |
| `instance Show<List<'a>> where Show<'a>` | `instance<A, using Show<A>> Show<List<A>>` |

Earlier source spellings remain accepted. Rebuild existing module objects
with the new compiler. Version 7 stores method parameters, constructor
arities, constraints, instance heads and associated types. Rebuild a
dependent module when a changed instance selection makes its compiled
assumptions invalid.

## Built-in operator classes

The arithmetic operators are themselves type-class-constrained, so you
get the same overloading for free — no `instance` declarations needed.
`+` requires `Plus` (the numeric types and `String`), while `-`, `*`,
`/`, and unary minus require `Num` (numbers only); you can write them too:
`def larger<A, using Num<A>>(x: A, y: A): A = if(x > y) x else y`. An unannotated helper
therefore infers a *polymorphic* signature instead of being pinned to
`Int`:

```klassic
def add(x, y) = x + y     // <A, using Plus<A>>(A, A) => A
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
