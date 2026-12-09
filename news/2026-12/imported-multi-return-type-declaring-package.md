# An imported multi checks its return type in its own package

An exported `multi` whose return type is a `my class` of the module's package
failed its own return check when the importer called it:

```raku
unit package Op::D;
my class Dec { has $.y; }
multi sub mk2(Int $x --> Dec) is export { Dec.new(y => $x) }
# importer: mk2(2) -- "expected Dec but got Op::D::Dec"
```

An imported multi runs through its code object, and that call path resolved
the return type only as a type capture, after the routine's frame was gone, so
`Dec` was looked up from the caller. It now resolves the type against the
routine's declaring package, as the named call path does; both share
`resolve_return_spec_in`.

Operator::dB's `t/02-arithmetic.t` (`multi sub postfix:<dB>(Numeric $val -->
Decibel)`) now passes all 23 assertions, as on rakudo (#20810).
