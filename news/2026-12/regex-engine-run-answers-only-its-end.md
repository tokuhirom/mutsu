# A regex engine run answers only its end

`rx_run_in`, the compiled regex engine's loop, returned
`Option<(usize, RegexCaptures)>` by value, so every entry moved a
`RegexCaptures` out to its caller. A span-only walk (`.split`, `.comb`,
`subst`'s span pass) then dropped an empty one per match. The run now
answers the match's end alone. A `Goal::First` / `Goal::End` match leaves its
captures in the scratch's pattern level, with the run's grammar instance
filed on them, and the caller that wants them moves them out
(`Levels::take_top`). The scan loop hands its callback the levels rather
than a captures value.

Callgrind, `BENCH_DET=1`, warm, against the previous slice (#19759):
`bench-regex-split-subst` −5.7%, `bench-regex-long-subject` −3.3%,
`bench-regex-global` −2.0%, `bench-regex-scan-walk` −1.4%,
`bench-regex-assertion` −0.8%, `bench-regex-match` −0.6%,
`bench-regex-capture` −0.4% instructions (#19752).
