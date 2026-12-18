# A grammar's proto NFAs survive token changes elsewhere

Registering a token anywhere (a mixin like `WordFormParser but Roles::French::WordedNumberSpec`
composing its role's tokens) moves the global token generation. Before this change, every grammar's
argument-less subrule resolutions then went stale, were resolved and parsed again into new
candidate lists, and each new list rebuilt its proto NFA from scratch.
`Lingua::NumericWordForms` composes 19 language mixins while it runs, and a script that parses
Armenian numbers between those compositions built 1,276 proto NFAs.

Two caches now check whether the work they hold is still right, instead of only comparing the
generation:

- A stale argument-less candidate list is kept when the same definitions resolve again and every
  candidate's parse still gets the same answers to the questions it asked (ADR-17640's recorded
  plan inputs). The same `TokenCandidates` object comes back.
- A proto NFA records what its build read (body stability, the candidate lists it inlined by
  identity, whether an empty resolution is a grammar method). It is kept when every one of those
  answers is unchanged. Debug builds rebuild it on each such reuse and compare (#22704).
