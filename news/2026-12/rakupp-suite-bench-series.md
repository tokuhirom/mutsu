# Raku++'s own benchmark suite is timed daily on mutsu, Rakudo and Raku++

Raku++ publishes how its own benchmark kernels (`tools/bench/` of
[ash/rakupp](https://github.com/ash/rakupp)) run on Raku++, Rakudo and mutsu,
measured on its machine whenever it writes up a release. The bench CI now
takes the same kernels to our runner: once a day, the first hourly bench run
whose newest `rakupp-suite` row is over 23 hours old also runs
`scripts/bench-rakupp-suite.py`, which times every kernel of Raku++'s
`tools/run-bench.raku` list on the three engines in the same job (7
interleaved rounds, whole script, mutsu with the JIT on). The kernels come
from Raku++'s source at the release tag whose binary is timed, so bumping
`RAKUPP_VERSION` in `bench.yml` moves the engine and the suite together.

Rakudo is the oracle: a kernel mutsu fails or answers differently gets no
mutsu point, and the job summary says why. The rows go to a new
`rakupp-suite` series on `bench-data`, rendered on the site as
`rakupp-suite-trend.html` and linked from the bench-trend page;
`scripts/bench-visualize.py` gained `--title`, `--series` and `--intro` for
that page.

The first local run (Raku++ v5.12.0, 22 kernels; `issue47` needs
Math::NumberTheory and is skipped) found one wrong answer and two kernels
where mutsu is slower than Rakudo:

- `pi` prints wrong digits after ~320: `Int / Int` ignores
  `$*RAT-OVERFLOW = FatRat` (#22466).
- `multiwhere` / `multiwhere-steady`: a multi method call with a `where`
  candidate is 6-19x Rakudo (#22467).
- `objects-steady`: `.new` with named arguments inside a sub or method is
  1.8x Rakudo, against nearly free at the mainline (#22468).

`benchmarks/rakupp-suite-tracking.toml` links those issues from the page.
