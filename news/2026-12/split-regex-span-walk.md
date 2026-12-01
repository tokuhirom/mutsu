# A regex split walks all its separators in one engine entry

`.split(rx)` searched for each separator separately. Every search was a fresh
engine entry: it took the scratch state, built a new candidate-position
iterator from the previous separator's end, and snapshotted the match's
captures. On a 256 KB subject split on `/ \s+ /` (46,000 separators) that came
to about 2,100 instructions per piece. Raku++ took 2.7 ms where mutsu took
11 ms.

`.comb(rx)` already walked the whole subject in one entry and recorded only the
match spans. A split that reports no separator `Match` (no `:v`, `:kv` or `:p`)
needs nothing more than those spans, so it now takes the same walk. The new
`rx_scan_spans_with` hands each span straight to the split's result sink.

Some patterns would report different spans in a span walk than in a full
match, and those keep the per-separator search:

- a pattern with a code block, which a full match must run;
- a `<(` or `)>` capture marker, which narrows the separator;
- `:ignoremark`;
- an anchored pattern.

`bench-regex-split-subst` (JIT on, `BENCH_DET=1`): 179.3M to 135.2M
instructions (-24.6%). Measured warm, best of 7:

- `split(/ \s+ /)`: 11.1 ms to 5.0 ms;
- `split(/ \n /)`: 1.41 ms to 0.82 ms, now ahead of Raku++'s 1.00 ms (#19685).
