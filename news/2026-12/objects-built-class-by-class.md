# Attributes that a class and its parent both declare

- `class B { has $.a = 1; submethod BUILD { } }; class C is B { has $.a = 2 }`
  keeps one `$!a` for each class. With a `BUILD` or a `TWEAK` in the hierarchy
  the parent used to get the child's value, or none. `.^attributes`,
  `get_value`, `set_value` and `clone(a => 3)` know both as well.
- An initializer that is a literal is checked against the declared type:
  `has UInt $.a = "5"` and `has Num $.a = True` are refused. `has $.a = fail`
  stores the Failure. `has Int $.a = Nil` is `Int` also in a class with a
  shaped or native array attribute.
- An attribute with a coercion type refuses a type object that it does not
  convert (`has Int(Str) $.a` given `Any`).
- `my %h = <8>`, `= 1|2` and `= *`, and the same for a `%` attribute, die with
  `X::Hash::Store::OddNumber` instead of making a hash of one key.
- An argument of the wrong type is reported before a missing required
  attribute, and an argument named like a private required attribute does not
  count as its value.
- `has &.l is default(8)` is a compile-time error, `Scheduler.new` asks for the
  methods of the role, and `.Capture` of an object without public attributes is
  `\()`.

(#25160, #24636)
