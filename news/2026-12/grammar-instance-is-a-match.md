# A grammar object is a `Match`

`Grammar` is a subclass of `Match`, and now its objects behave as one:
`G.new` gists as `｢｣` and answers `.Str`, `.chars`, `.list` and `.raku`;
`G.new(:orig("abc"), :from(1), :pos(2))` builds that match, as `Match.new`
does; and the `self` of a method called as a rule shows the text matched so
far. A `class M is Match` keeps the attributes it declares.

Type arguments on an enum, a subset or a constant that names a plain type
(`constant K = Int; my K[Int] $x`) are refused at compile time, as they
already were on a class.
