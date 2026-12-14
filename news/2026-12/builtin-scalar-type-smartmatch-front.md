# `$str ~~ Positional` answers a repeat from the type memo

A smartmatch of a built-in scalar (`Str`, `Int`, `Num`, `Bool`, `Rat`, ...)
against a bare type name already found its answer in the per-(scalar type,
type) memo, but only after the whole smartmatch protocol had run in front of
it: native-type, lazy-list, user-`ACCEPTS`, WhateverCode and pair checks,
about 3k instructions per match. Once a full match has stored the answer,
and the type is not a class or role the program declared (whose type object
may carry its own `ACCEPTS`), the `~~` type lane now gives it directly
(#17876).

With a module loaded, each match also paid for the block's import sets
(whether a `use` binds the type name as a term or routine), a drain of the
caller-variable writeback set that a module load leaves non-empty, and a
SipHash of the name in the module-visibility table. The import-set miss is
now remembered at the site for the import tables' generation, a match that
ran no code skips the writeback drain, and the module-provider tables use
the Fx hasher.

Measured on a release build, per loop iteration of
`for ^$n { my $x = $v ~~ Positional }` (callgrind instructions): 6.0k -> 3.1k,
and with `use SBOM::CycloneDX` 7.1k -> 3.5k. With `$x = ...` instead of a
`my` the loaded run is 0.17k above the plain one, of which the match itself
is 0.07k; the rest is the assignment and the `my` declaration under a loaded
module (#18020). Wall clock is now 0.27-0.29 us per iteration against
rakudo's 0.26-0.31 us (was 0.66 us).
