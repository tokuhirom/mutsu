# A look-around regex literal takes the `~~` regex-literal lane

`$str ~~ /…/` against a plain regex literal has a lane of its own (#19683). It skips the
general smartmatch op's readonly override, Proxy and junction probes and its three dispatch
layers. A literal is admitted only when every name its pattern can read is either absent or
carried by the literal's closure. The names come from a text scan of the pattern, which is a
deliberate superset.

That scan read `<?before …>` and `<!after …>` as subrule calls and named `&before` and
`&after`. No closure carries those, so every regex with a look-around left the lane and paid
for the general op, about 2,000 more instructions per match than the lane. The regex parser
turns those spellings (with `?`, `!` or `.`, or bare, followed by whitespace and a body) into
look-around atoms whatever is in scope, so the keyword never names a routine. The scan now
skips the keyword and still scans the body. In a pattern with embedded code the scan is
unchanged, because there `<before` may be a less-than followed by a call.

`bench-regex-assertion`, where five of the eleven patterns are look-arounds, dropped by 15.89%
in instructions (callgrind, `BENCH_DET=1`, warm). The other regex rows and `bench-string`
moved by less than 0.25%.
