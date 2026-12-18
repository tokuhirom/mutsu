# A failed `.parse` of a 6.c/6.d grammar no longer re-matches to build an unseen diagnostic

When a full `Grammar.parse` fails, mutsu built an `X::Syntax::Confused` inside a
handled `Failure`. To find the position for it, it ran the start rule a second
time over the input, enumerating every end with code atoms inert. For a grammar
declared before 6.e, `.parse` returns `Nil` on failure, so that `Failure` was
dropped without anyone seeing it.

The failure path now checks the grammar's language revision first. A 6.c/6.d
grammar skips the second match. A 6.e grammar still gets the full diagnostic,
because its `Failure` is returned.

Anton's Armenian-number-parsing benchmark tries several language grammars from
`Lingua::NumericWordForms` on each input, and 429 of its 515 parses fail. The
diagnostic probe was a third of its instructions: 7.58G -> 5.16G instructions, and
1.03 s -> 0.80 s wall (profiling build). The `:ignoremark` target re-stripping that
#22602 also names happened inside that probe (the probe runs without a published
match target), and is now 0.7% of the run.
