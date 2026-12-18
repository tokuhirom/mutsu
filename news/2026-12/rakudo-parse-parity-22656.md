# 26 more constructs parse as Rakudo does

A sweep of 39 Raku projects through `mutsu-syntax` found 27 constructs that
Rakudo 2026.11 parses and mutsu rejected or diagnosed (#22656). 26 of them now
parse, among them the `S` (sequential) metaoperator (`S%%`, `S..`, `Sorelse`),
bracketed compound assignment (`$x [&&]= 1`), negated metaoperator bases
(`[!~~]`, `X!==`), `gather ... for ...`, `[...]` reductions, `when C -> $v { }`,
`.&?ROUTINE`, `:for` colonpairs, type captures in a sub-signature
(`:(::T, \x)`), `Int [$a, $b]` parameters, `anon enum NAME <...>`,
`use lib:from<Perl5> PATH`, `/< ( >/`, `get -> ... { }` and
`my %h{Int} .= new(...)`. The RakuAST view of anonymous regex literals and
keyed-hash `.=` declarations no longer reports diagnostics.

Still open: `my Positional[my class X { }] $t` (a class declared inside a
type argument) and the `RakuAST::MetaInfix::Sequence` node for `S` operators.
