# Declarations, attributes and literals closer to rakudo

- A second `my method` or `our method` of one name in a class or role is
  refused, and so is a `multi submethod` beside a `multi method`.
- `class C is foo(3) { }` reports the unknown parent, and `is rw(3)` is
  accepted.
- `$?ROLE` has its value in the default of a role's attribute, and a role mixed
  into a value sees that value's class as `::?CLASS`.
- `.raku` and `.gist` list the attribute of a parent class that has the same
  name as one of the class.
- `$b.A::w = "x"` checks the type of the attribute; a role is no qualifier.
- `class C is Hash { }` has `.default`.
- `.WALK` works on values of the core types.
- `my Array[Int:Q] $a` and `-> Int:Q $a { }` are `X::InvalidTypeSmiley`.
- `ww` and `« »` quotes read colonpairs as words: `qqww{a :b<c> d}` holds a
  pair.
- `<½ x>` holds a `RatStr`, `<1/٣>` is a `Rat`, and `<-½ x>` is a word list.
- `"camel"` and `"beer"` are radixes of `.base` and `.parse-base`.
- `:16(Str)` is `X::Multi::NoMatch`, and `q:b(1)<a>` an invalid adverb value.
