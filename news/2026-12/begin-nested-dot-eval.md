# A nested BEGIN runs `.EVAL` of literal text at parse time

A `BEGIN` nested in a routine whose `.EVAL` is called on literal text (`q[helper()].EVAL`) now
runs when the parser reaches it, like one calling `EVAL` on that text (#20166, ADR-20414 A2).
The loader already read the text of the method form to see which names it reaches, but the check
that the rest of the body is not reflective stripped only the `EVAL` routine form. The method
form was left in, so the body counted as reflective and the `BEGIN` kept its place in the
BEGIN-time prologue.

```raku
my $r;
sub f { multi sub helper(Str) { 'm' }; BEGIN $r = q[helper('x')].EVAL }
say $r;   # m
```

As with `EVAL`, text that names a variable of the scopes around the `BEGIN` still keeps it in the
prologue, and so does `.EVAL` on computed text.
