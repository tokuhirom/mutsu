# A BEGIN reaches a lexical class of its scope at parse time

A `BEGIN` in a block or a routine that names a `my class` of the scope around
it (or of the unit's top level) now runs at parse time, as on rakudo, instead
of waiting in the BEGIN-time prologue:

```raku
sub f { my class K { method m { 42 } }; BEGIN say K.m; K }
```

The parse composes a purely declarative lexical class outside any package
when it closes the declaration, under its ADR-0047 declaration-site key
(`K\0<decl_id>`), so two same-named lexical classes of different scopes stay
two types. A parse-time `BEGIN` binds the name to that key for its run, and
the unit's declaration adopts the composed class as a re-entered site: its
methods take the bodies the unit compiled in place, with the readonly
bindings of the declaring scope. ADR-20414, #20166.
