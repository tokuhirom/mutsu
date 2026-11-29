# A twiddled clone owns its `@` and `%` attributes

`$obj.clone(:attr(v))` now gives the clone its own `Array`/`Hash` for every
`@`/`%` attribute. A whole assignment such as `@!lines = ()` in the clone no
longer clears the original's or a sibling clone's array. rakudo behaves the same
way, because with twiddles `Mu.clone` runs `nqp::clone` on every attribute. A
clone without twiddles still shares the attribute with the original, as in
rakudo.

Data::Dump::Tree depends on this. Each dump does `self.clone(|%opts)` and then
resets `@!renderings`. With `:flat`, the nested horizontal renderer used to lose
every block except the last, and `t/04_flat.rakutest` passed only 5 of its 23
tests. It now passes all 23, as on rakudo.

mutsu copies the elements, while rakudo shares the element buffer until the next
STORE. So a `push` through a twiddled clone stays in the clone. That difference
is recorded as a pending divergence (`docs/rakudo-divergences.md`, C14).
