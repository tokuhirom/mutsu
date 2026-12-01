# A literal or class look-around no longer starts a nested regex run

A look-around such as `<?before 'kg'>`, `<!after \d>` or `<?after 'price='>` used to run
its body as a nested run of the regex engine: a scratch area taken from a thread-local
stack, a capture level reset, the run loop's prologue and epilogue, and a capture set
built only to be thrown away. Most look-around bodies are just literals and character
classes, so that overhead cost several times what the body's own tests did.

A compiled program now records when it is *straight*: one-grapheme atoms one after
another, then the end. Such a run has no choice point, captures nothing and runs no code,
so its one possible end is its atoms matched in order. A look-ahead, the forward
look-behind search and the flipped look-behind over the reversed window now answer a
straight body by testing its atoms with the same `rx_atom_at` the run would call, without
entering a nested run. A body whose enclosing regex has `:my` lexicals still takes the
nested run, as does a `:m` body and a look-behind tested while an LTM prefix is measured.

`bench-regex-assertion` dropped by 5.47% in instructions (callgrind, `BENCH_DET=1`,
warm). The other regex rows and `bench-string` moved by less than 0.25%. The new test
`t/regex/regex-lookaround-straight-body.t` checks 28 look-arounds over combining marks,
`\r\n`, CJK text, `:i` and `:m` against rakudo's answers.
