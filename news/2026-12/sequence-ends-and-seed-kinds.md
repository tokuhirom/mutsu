# Sequences end where rakudo ends them for `-Inf`, type objects and complex numbers

The end and the seeds of `...` follow rakudo in more cases (#24475):

- `-Inf` is an ordinary end that the sequence counts down towards
  (`1 ... -Inf`); it used to mean "endless" and count up.
- A type object ends the sequence at the first term it accepts, parent types
  included: `1 ... Any`, `1 ... Cool`, `1 ... Nil` are `(1)`.
- Complex seeds step by one towards the end, and a real end meets a complex
  term (`1+0i ... 4` no longer runs for ever).
- A `Version` or a `List` seed has no next term, and says so; the sequence
  went on counting from 1.
- The first closure among the seeds generates every later term.
- Seeds that show no pattern are handed out except for the last three before
  `X::Sequence::Deduction` is thrown, with an end as well as without.
- `() ... 3` and `3 ... ()` have rakudo's messages.
- Built-in routines work as generators: `1, &sin ... *` died with
  "Too few positionals passed".

A lazy array is now `eqv` itself instead of throwing `X::Cannot::Lazy`.
