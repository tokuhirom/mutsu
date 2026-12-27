# `my (::T $x) := …` declares the type `T`

A type capture in a declaration is now a type of the scope around it, as in
Rakudo. The program was refused before with "Undeclared routine: T":

```raku
my (::T $x) := (5,);
say T.^name;      # Int
my T $y = "a";    # dies: expected Int but got Str
```

It works for nested, named and sigilless elements and for a later element of
the same signature (`my (::T $x, T $y) := (5, 6)`). Without a bind (`my ::T $x`)
the type is Rakudo's `NQPMu` (#25006).

A captured parameter with a default (`sub f(::T $x = 7)`) now gets the default
when the argument is left out; it was `Nil` before.
