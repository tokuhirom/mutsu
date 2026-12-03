# `try` and `use fatal` throw a Failure only where rakudo's FATALIZE sees it

A Failure used to be made fatal by two mechanisms. The compiler fatalizes
every call result in a `try` block or a `use fatal` scope
(`OpCode::FatalizeCallResult`, #18624). Older run-time checks also threw an
unhandled Failure wherever it flowed: into an assignment, a list, array or hash
literal, a call argument, a `return`, a closure's or map block's result, and a
sunk list. Rakudo throws none of these when the Failure comes from a variable,
so `try { my $x = $f; 1 }` now yields `1`, as it does there (#19910).

The run-time checks are retired, and the compile-time rule covers what they
used to catch:

- An operator is a call, so `+"a"` and `5 div 0` throw under `use fatal`.
- `use fatal` covers its whole block, so a call written before the pragma in a
  routine, closure or method is fatalized too.
- A method body declared under `use fatal`, or holding the pragma, fatalizes
  its calls.
- A `try` block whose last statement reads a variable holding an unhandled
  Failure throws it, as rakudo does.
- The statement form `try STMT` stays non-fatal when a modifier follows it:
  `try push @x, .abs with 12 div $_ for 0..4`.
- A routine declared under `use fatal` runs on the interpreter rather than
  TRIR, which does not model the fatalized call.

`t/exceptions/failure-fatalize-value-flow.t` pins the cases against rakudo.
