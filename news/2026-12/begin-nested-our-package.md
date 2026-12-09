# A BEGIN reaches an `our` package of its block or routine at parse time

An `our` class or role declared in a block or a routine body now composes when
the parser closes it, as rakudo composes it, instead of only at the unit's top
level. The scope binds the name to that package, so a parse-time `BEGIN` of the
scope (or of a scope inside it) reaches it:

```raku
my $m;
sub f { class InSub { method m { 'm' } }; BEGIN $m = InSub.new.m }
say $m;   # m, before f is ever called
```

Before, such a `BEGIN` was refused ("it names InSub, which is neither core nor
reachable") and kept in the BEGIN-time prologue, holding every later `BEGIN`
of the unit there too (ADR-20414, #20166). The `MUTSU_TRACE=begin` survey also
names two causes it used to leave silent: a `multi` or `proto` the parse does
not install, and a `BEGIN` whose body the closed analysis refuses.
