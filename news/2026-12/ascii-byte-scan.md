# A scan of a long ASCII subject searches its bytes

The prefilter narrows an unanchored match's candidate starts by searching for something every
match must hold: a literal prefix, a literal somewhere inside, a leading `$var`'s text, or one
of a small set of first characters. Those searches walked the subject's `[char]` view, at
most 32 characters per test.

On a subject of at least 256 characters that is all ASCII, a byte index is a char index. Such a
scan now asks the subject's bytes instead, through the `memchr` crate: `memmem` for a literal,
`memchr`/`memchr2`/`memchr3` for a first-character set of at most three bytes. The crate picks
SSE2, AVX2 or NEON code at run time, with no `unsafe` of mutsu's own. A pattern's literal builds
its searcher once and keeps it, because a `:g` loop scans once per match. Shorter subjects,
non-ASCII ones and the case-folded or mark-stripped copies keep the `[char]` search.

Callgrind Ir, `BENCH_DET=1`, warm: `bench-regex-long-subject` −7.22%, `bench-regex-global`
−1.34%. No other row moved by more than 0.55%.
