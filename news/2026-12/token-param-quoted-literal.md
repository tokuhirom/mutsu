# A quoted `'{'` no longer hides a token's optional parameter

A grammar token with an optional, defaulted or typed parameter
(`token uq($type?) { '{' { say $type } }`) has its body rewritten with the bound
value before it is matched. The three text passes that do this did not skip
regex quote literals. A quoted `'{'` was taken for the start of a code block
that ran to the end of the pattern, so the parameter inside the real block was
never baked and read `Any`. A quoted `'$type'` was spliced as if it were the
parameter, and a quoted `'<'` was read as a subrule call.

Each pass now copies a single-quoted literal (`'…'`, `‘…’`, `‚…’`, `｢…｣`)
through unchanged. The literal's end comes from the shared regex quote scanner
(`RegexQuoteCursor::single_quote_literal_end`), not from a fourth copy of the
quoting rules. Alma's `token unquote($type?) { '{{{' … }` now checks its type,
and its `t/features/unquote.t` passes (#20744).
