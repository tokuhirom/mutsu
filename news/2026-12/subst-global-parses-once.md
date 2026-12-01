# `s:g///` parses a static pattern once per scan

A global substitution finds its matches one at a time, and each find started from the
pattern's text. A static pattern, one that names no variable, is served from the
regex-parse cache. But reaching the cache entry meant scanning the pattern text to decide
that it is static, then hashing it into the cache. That cost about 800 instructions per
match, more than matching a short pattern like `<[0..9]>+` itself.

The scan now keeps the first parse in a `ScanParseMemo` for the rest of its loop, under the
key the cache itself uses: the current package and the token-registry generation. If either
changes between two finds, for example because code run by the match declared a token, the
memo parses again, exactly as the cache would. A pattern that names a variable is still
parsed for every find, because its scalars are read at match time.

`bench-regex-global` dropped by 4.83% in instructions (callgrind, `BENCH_DET=1`, warm). The
other regex rows and `bench-string` moved by less than 0.1%.
