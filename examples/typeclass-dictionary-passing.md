# How a generic call selects an instance

A dictionary is a useful way to think about the methods that a constraint
makes available. Klassic resolves the implementation statically.

~~~klassic
typeclass Show<A> {
  def show(x: A): String
}
instance Show<Int> {
  def show(x: Int): String = "Int(#{x})"
}
instance Show<String> {
  def show(x: String): String = x
}

def display<A, using Show<A>>(x: A): String = show(x)

println(display(42))
println(display("hello"))
~~~

The body of `display` can call `show` because the declaration requires
`Show<A>`. At the first call the compiler selects `Show<Int>`. At the
second it selects `Show<String>`. A generic wrapper can pass that
requirement along, even when it comes from another module.

## When the input alone is insufficient

In [generic-using.kl](generic-using.kl), both conversions accept an
`Int`. The expected result in `val text: String = change(42)` selects
`Convert<Int, String>`. The call `convert<Int, Double>(42)` explicitly
selects the other implementation. Without either hint, `convert(42)`
is ambiguous.

## Across module boundaries

A compiled generic definition carries its requirements in the module
interface. At a concrete use the compiler checks the full argument list
against the visible instances and their requirements. A unique most
specific match determines the methods and associated types. If a new
specialization changes a choice already compiled into a module, rebuild
the module that made the choice. See [compiled modules](../docs/compiler/compiled-modules.md).
