# A nested BEGIN calls a scope token that reads the scope, at parse time

A nested `BEGIN` whose regex calls a `token`, `rule` or `regex` of a scope
around it now runs at parse time even when that token's pattern runs a code
block or interpolates a variable of the scope (#20166, ADR-20414). Before
this, only tokens that read nothing of their scope were declared again for
the run.

```raku
my $count;
sub f {
    my $c = 0;
    my token ct { x { $c++ } };
    BEGIN { 'xxx' ~~ /<ct>+/; $count = $c }
}
say $count;   # 3
```

The closed analysis now adds what the token's pattern reads and calls (its
code blocks, quantifier blocks, interpolated variables and subrule arguments)
to the `BEGIN` body's own reads. The variables are then bound through the
same parse-time scope copies the body uses. `$/` and its captures inside a
code block belong to the match in progress, so they are not counted as reads
of the scope. A token the `BEGIN` declares itself is analysed the same way.
One whose pattern the analysis cannot read, such as a `multi` token or one
that declares `:my` variables, keeps the `BEGIN` in the prologue.

In `t/control/begin-prologue-inner-calls.t`, 8 BEGINs are now kept, down
from 20. The first one kept is now the `GLOBAL::`-qualified call.
