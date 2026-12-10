# A nested BEGIN reaches its routine's parameters and EVALs its scope's variables at parse time

A `BEGIN` nested in a routine now runs when the parser reaches it when it reads one of the
routine's parameters, or when its literal `EVAL` text names a variable of the scopes around it
(#20166, ADR-20414 A2). Both kept the `BEGIN` in the BEGIN-time prologue before.

A parameter holds its type object at BEGIN time, as on rakudo. An array or hash parameter holds an
empty container of its type, and a `&` parameter holds `Callable`. What the `BEGIN` writes to a
parameter is not kept, since the call binds it. An `EVAL` text is compiled against the same
parse-time copies of the scope's variables that the `BEGIN`'s own code uses.

```raku
my ($t, $e);
sub f(Int $p) { my $x; BEGIN $t = $p.raku; BEGIN $e = EVAL q[$p.raku ~ $x.raku] }
say $t, ' ', $e;   # Int IntAny
```

A typed parameter read in the prologue gave `Any` instead of its type object. That path now
applies only when an earlier `BEGIN` is kept there. A typed `&` parameter (`Int &cb`) still keeps
its `BEGIN` in the prologue, since its BEGIN-time value is a parameterized `Callable`.

In `t/control/begin-prologue-inner-calls.t`, 24 nested BEGINs are now kept, down from 26 together with #20806 (the `.EVAL` method form).
