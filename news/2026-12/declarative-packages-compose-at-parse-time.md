# A declarative package composes when the parser closes it

rakudo composes a class when its parser closes the declaration, so a `BEGIN`
after it can name the class or add methods to it:

```raku
class Foo { method a { 1 } }
BEGIN { Foo.^add_method('b', method { 2 }); say "begin" }
```

mutsu composed a package at parse time only when its body ran a declarator
slang action (ADR-19959 slice 2). Every other package was registered by the
unit's run, so such a `BEGIN` waited for the BEGIN-time prologue (#20243).

Now a purely declarative package at the program's top level also composes at
parse time (ADR-19959 §2.1). Its body may hold only attributes and methods,
and its header only `is` parents. The unit adopts the composed package, and a
parse-time `BEGIN` may name it or change it through its metaobject.

A package keeps the run-time registration when any of these holds:

- it composes a role;
- it names a type the parse does not know yet;
- it has a default or trait that reads the unit;
- it follows an effect the prologue runs, such as a kept `BEGIN` or an
  `augment`.
