# Specializing tier: grammar action methods

ADR-22739, the grammar-action slice handed over from the Armenian
benchmark work. An action method called by a grammar's parse now goes
through the method-call plan of its class, the way a call site does, so it
skips the general dispatch and reaches the specializing tier. A compiled
body understands what an action body does: `$<name>` of its `$/`, `.made`,
a Match's truth, `$/.values[k]` and `make`. Each one checks that no user
method or routine takes the call from the built-in (a grammar's own
`values`, a lexical `make`), and stops the run otherwise.

A lazy Match was materialized by three probes on this path: the profile's
kind of a value, the kernel's value classification and the plan's
argument keys. Each now reads the Match's class from its capture node.

The tier compiles a body after 200 entries instead of 1,000. An action
grammar spreads its calls over many short methods (the Armenian parse
makes 15,488 action calls over about 70 methods); at 1,000 most of them
never compiled.

On `Raku/numeric-word-forms/Armenian-number-parsing.raku` (Anton's
application benchmarks) the instruction count went from 1.298G to 1.088G
(-16.2%, `MUTSU_SPEC_TIER=off` against on).
