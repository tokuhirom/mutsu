# A look-behind no longer allocates or re-derives its bound per position

`<?after X>` / `<!after X>` is evaluated at every candidate position, and each
evaluation re-walked `X` for its grapheme bound and reversed the window before
the position through two heap allocations and a per-character cluster walk.
That made up about 14% of `bench-regex-assertion`, the regex row furthest behind
Raku++ (1.98x on `@section+jit`).

The bound of a pattern that calls no rule is now derived once per pattern
(`PatternDerived::max_graphemes`). A window of at most 64 one-codepoint
clusters (ASCII other than `\r`) is now reversed into a stack buffer. Marks,
CRLF and longer windows still take the cluster-aware reversal. On
`bench-regex-assertion` this takes whole-run instructions from 143.4M to 132.1M
(-7.9%) and the warm section 6-7% down (median of 15 interleaved runs).
