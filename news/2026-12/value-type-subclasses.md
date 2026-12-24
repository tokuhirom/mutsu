# Subclasses of value types, and `[*-2 .. *]`

A class can inherit from `Complex` and `FatRat` and be constructed
(`class C is Complex {}; C.new(1, 2)`); both constructors used to die with
"only takes named arguments". An instance of a subclass of `Int`, `Num`, `Rat`,
`FatRat`, `Complex`, `Str`, `Date` or `DateTime` is now identified by its class
and value, as in Rakudo: two equal ones are `===`, a `Set` or an object hash
holds one of them, and `.WHICH` is `C|1|2` (#23804).

`class A is Bool`, or any other enum, is refused ("Bool does not support
inheritance, so A cannot inherit from it"), and so is a role with required
methods as an `is` parent (`class A is Iterator`: "Did you mean to use "does"
instead?").

`@a[*-2 .. *]` names the last two elements. The bare `*` endpoint was counted
as a second parameter, so the range ended at the element count, and a `Range`
answered an extra `Nil` (#23805).

`eqv` compares the endpoints of two ranges, so `(0 ^.. *) eqv (0 ^.. *)` and
`(0 ..^ *) eqv (0 ..^ Inf)` are `True`.
