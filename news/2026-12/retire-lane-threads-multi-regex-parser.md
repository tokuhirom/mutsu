# `lane:threads`, `lane:multi`, `lane:regex` and `lane:parser` are retired

The maintainer decided on 2026-12-12 that a lane with three or fewer open issues
is worked down and then retired, as `lane:nqp` was. Four lanes met that bar:
`lane:multi` had no open issue, `lane:threads` and `lane:regex` had three each
(icebox included), and `lane:parser` had one.

The four rows are gone from the lane table in `docs/lanes.md`, and the ranks
below them moved up. `lane:core` now notes that it covers cross-thread sharing,
multi dispatch and the regex/grammar engine. Parser issues carry `lane:rakuast`,
which already absorbed parser fixes during RakuAST Stage 2; the "Parser changes
during RakuAST Stage 2" section says so.

The open issues were relabelled: the `todo:perf` ones (#17640, #9929) to
`lane:perf`, the parser one (#21332) to `lane:rakuast`, and the rest (#16811,
#9932, #7609, #21238) to `lane:core`. The retired labels stay on closed issues
for history.
