# A closure a declaring BEGIN leaves sees the program's variables

A bare `BEGIN my &c = { ... $u ... }` that runs at parse time now binds the unit
variables it reached to the containers it ran against. The unit adopts those
containers, so the closure it declares sees what the program later writes. This
works at the top level and in a block or a routine (ADR-20414, #20166). Before
this change, the top-level form gave a wrong answer:

```raku
my $u = 1;
BEGIN my &c = { $u };
$u = 5;
say c();    # rakudo: 5; mutsu printed (Any)
```

The nested form (`{ BEGIN my &d = { $u } }`) used to stay in the BEGIN-time
prologue. It now runs at parse time.

A nested declaring `BEGIN` that ran at parse time also no longer stops later
nested `BEGIN`s from being lifted into the prologue. Its replay is only the
declaration of a literal. Previously, in
`{ BEGIN my $d = 1 }; my &f; sub g { BEGIN &f = { 1 } }; f()`, the second
`BEGIN` never ran, and `f()` died.
