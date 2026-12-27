# Coercion types follow Rakudo, and text methods ask the elements of a list

A comparison of some 9,600 small programs with Rakudo turned up differences in how values are
converted and how they show inside a container.

- **Coercion types.** `Num()`, `Int()`, `Version()` and the others convert an undefined value the way
  the method of the target does (`Nil` as `Num()` is `0e0` with a warning, `Str` as `Int()` is
  refused). An unhandled `Failure` is thrown when it reaches `Int() $x`, also in a `multi`; a handled
  one answers for itself. `my Pair() @a = {a => 1}` converts the pairs of the hash. A definite
  attribute such as `has Int:D(Str:D) $.x` must be `is required` or have a default.
- **Choosing a candidate.** `Int() $x` and `Int $x` are equally narrow for an `Int`, so the call is
  ambiguous instead of taking either one, and `is copy` no longer breaks a tie.
- **Text methods.** `@a.uc`, `%h.chars`, `split(" ", @a)`, `@a.match(...)` and their kin ask each
  element for its `Str`. They read an object as `C<19>` before, and a shaped array had none of them.
- **Typed arrays.** An array of pairs renders as `Array[Pair].new("a" => 1)`, which evaluates to the
  same array; `:a(1)` was a named argument there. An itemized list is one element of a `List` array.
- **Values.** `Array.new(%h)` holds the pairs of the hash, `%(a => 1..3).Bag` counts the range, a
  slip in a hash is an item, and a number with a role mixed in renders by its own type.
- **`.are`** gives the first type or role that all values share: `(%h, @a).are` is `Iterable`.
- `f(True)` with an argument `f` does not take is refused when it is called, not at compile time.

#25105
