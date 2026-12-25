# Set relations chain, and set equality reads a lazy operand

`A ⊆ B ⊆ C` now means `A ⊆ B && B ⊆ C`, with `B` evaluated once, as in
rakudo. The set relations (`∈`, `∋`, `⊆`, `⊂`, `≡`, `(elem)`, `(<=)`, ... and
their negations) chain with each other and with the comparisons:
`1 ∈ (1, 2) == 2` and `1 < 2 ∈ (2, 3)` are `True`. mutsu used to compare the
Bool of the first relation with the next operand (#24266).

`(1, 2).map({ $_ }) ≡ (2, 1)` is `True`: set equality (`≡`, `≢`, `(==)`, their
reductions and `Z`/`X` forms) took a `.map` or `.grep` nobody had read for an
empty list.
