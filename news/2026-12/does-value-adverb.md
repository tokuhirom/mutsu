# `does` / `but` take the `:value` adverb

`$obj does R :value($x)` failed to parse ("Two terms in a row"); Trait::Traced's
`Tracer::Default` writes `my ::?CLASS:D $tracer := $this.new does $mixin
:value($handle)`, so the module did not load. The `:value` adverb after the
right operand of `does` or `but` now initializes the role's one attribute, as
`R($x)` does, also with a role held in a variable. In RakuAST it is the
`ApplyInfix`'s `colonpairs`, as in rakudo, and `.DEPARSE` round-trips it
(#20550).
