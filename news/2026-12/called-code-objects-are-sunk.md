# `$c();` sinks what the block answers

A statement that calls a code object in a variable, an element or an attribute
(`$c();`, `@c[0]();`, `&!code();`) now sinks the value of the call as rakudo
does, also where the block hands back a variable:

```raku
my $rows = @lines.map({ .say });
my $run = -> { $rows };
$run();            # runs the lazy map; it did nothing before
```

The same holds for an object with a `sink` method, for an unhandled `Failure`,
and behind `do` or as the right operand of `&&` and `||`. A routine that answers
a container (`is rw`, `return-rw`) keeps it, and so does `$c() for LIST`
(#24885).
