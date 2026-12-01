# A greedy run's give-back filter looks past a closing capture group

When a greedy run like `\w+` has to give characters back, the engine first drops the
give-back counts that the next one-grapheme atom can be shown to reject. That atom is tested
at the position the run would give back to, using its ASCII set. If the run's own set and the
atom's set share no character, no give-back can succeed and none is tried. This only worked
when the atom came directly after the run.

In `(\w+) '='` the op after the run is the `CloseCapture` of the group. So every count was
tried: close the group, fail on `'='`, rewind the capture journal, try the next count. On a
pattern that scans every word of a line, such as `( \w+ ) '=' ( \w+ ) '=' ( \w+ ) '='` with no
match, that was most of the work.

Closing a capture group and filing an alias (`$<k>=[…]`) neither consume input nor fail. The
atom after them is still tested at the same position, so the filter now looks past them. The
captures of the counts it skips would have been rewound anyway.

`bench-regex-capture` dropped by 15.89% in instructions and `bench-regex-scan-walk` by 8.36%
(callgrind, `BENCH_DET=1`, warm). No other row moved by more than 0.42%.
