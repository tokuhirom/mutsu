# Wrong calls of private methods are refused while the program is compiled

- `$obj!name` outside a method of its class (`X::Method::Private::Unqualified`),
  `self!name` where the class has no such method (`X::Method::NotFound`, with
  suggestions) and `$obj!Other::name` without `trusts`
  (`X::Method::Private::Permission`) stop the program before it runs, as in
  Rakudo. They were found only when the call was reached.
- `Range.max` and `Range.min` refuse a positional argument
  (`X::Multi::NoMatch`); a comparator is given as `:by`.
- The value in `<:Script<Latin>>` is compared to the letter: `<:Script<latin>>`
  matches nothing.
