# A type's traits run before its body

Rakudo makes the type object of a `class`, applies the traits of its header,
and compiles the body only then. mutsu ran the traits after the whole body, so
nothing in the body saw what a trait did to the class:

```raku
class Person is table('people') { has $.name is column }
```

A `trait_mod:<is>(Attribute $a, :$column!)` that asks `$a.package.HOW.table`
got `(Any)`.

Now the header's traits run on the published type object before the body, and
an `also is NAME` runs at its place in the body. A `BEGIN` of the body runs
after them, still ahead of the mainline, whether it is a statement or gives a
value (`my $x = BEGIN { ... }`, `has $.x = BEGIN { ... }`). This holds for
classes, grammars, modules, packages and roles, and for their `unit` forms.
