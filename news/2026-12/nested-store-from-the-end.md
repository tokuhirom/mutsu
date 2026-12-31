# `@rows[*-3][0] = 1` before the first row is an error

A store through two subscripts whose `*-N` came to an element before the first
one (`@rows[*-3][0] = 1` with two rows, `@rows[0][*-9] = 1`) was dropped
silently. It now fails with `X::OutOfRange`, as in Rakudo. `@rows[*-1][0] ~= $x`
also no longer calls the `*-1` code for every store and is several times faster.
