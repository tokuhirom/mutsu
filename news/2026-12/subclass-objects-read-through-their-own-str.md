# Objects of a class with its own `Str` are read through it everywhere

A built-in that wants the text of an object now asks the `Str` its class
declares, also where the class is a number or where the text is part of a regex
(#24805):

- `class V is Int { method Str { "VS" } }`: `.uc`, `.chars`, `.join`, `.comb`,
  `.split`, `.fmt("%s")`, `$v ~ "x"` and the other text methods read `VS`, not
  the digits. The same goes for a number with a role that has a `Str`.
- `/$obj/`, `/<$obj>/`, `/@objs/`, `/(@objs)/`, `/<{ $obj }>/`: the pattern was
  the default rendering (`V<12>`). `<$obj>` reads `Stringy`, `$obj` reads `Str`.
  Code in such a text is still refused without `MONKEY-SEE-NO-EVAL`.
- `"abc".contains($obj)`, `.index`, `.starts-with`, `.chomp`, `.match`, `.subst`
  and their kin read the `Str` of a `Cool` object and refuse any other one.

A subclass of a built-in type behaves as that type in more places:

- `1..$v`, `$v..5` and `^$v` with an object that is an `Int` count its number.
  Such a range had one element.
- An object that `is Pair` is a pair where a `Bag`, a `Set`, a `Mix` or a hash is
  made of it, in `%h.push`, `.invert` and `.pairup`, and two equal ones are `===`.
- `Duration.new($tai)` in a subclass makes a `Duration`; a subclass of `Instant`
  has no `new`, and its `from-posix` makes an `Instant`.

`s<b> = 2` with a sigilless hash `\s` assigns to the hash instead of running a
substitution on `$_` (#24808).
