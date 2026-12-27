# Objects of classes derived from built-in types

- `class A is Array { has $.t = 7 }; A.new(1)` makes the object as Rakudo's `new` of `Array` does: the attributes stay without their defaults, `is required` is not asked, and no `BUILD` or `TWEAK` runs. The same holds for `Int`, `Num`, `Rat`, `Complex`, `List`, `Hash`, `Map`, `Set`, `Bag`, `Mix`, `Range`, `Pair`, `Seq` and `Version`. A class derived from `Date`, `DateTime` or `Cool` still runs them.
- An empty object of an `is Array`, `is List`, `is Hash`, `is Set` or `is Seq` class is false.
- An object of an `is Array` or `is Hash` class is the number that its own `elems` answers, in `+$obj`, `$obj + 1` and `.Int`.
- `.list`, `.eager`, `.item`, `.hash`, `.push` and `.splice` answer an object of the class.
- An object of an `is Pair` class fills a hash (`my %h = $pair`), and two with the same key and value are `===`.
- `.WHICH` of an `is Version` object works, and `$obj ~~ v1.2` compares versions.
- `A.new(:year(2021)).later(:1month)` works for an `is Date` class with attributes.
- `A.new("boom", :t(4))` of an `is Failure` class has the message `boom`, without the named argument.
- `A.new` of an `is Instant` class dies with `X::Cannot::New`.
- `Array.shape` answers `(*,)`.
- The `.gist` of an exception and the `.raku` of a date no longer show an internal name when a `my class` of that name was declared before.
