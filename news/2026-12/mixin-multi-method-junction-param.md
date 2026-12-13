# A mixin's `Junction` candidate takes a Junction argument whole

`$v but role { multi method w(Junction $j) { ... } }` autothreaded `$v.w(1|2)`
over the junction's values instead of calling the `Junction` candidate once.
Junction threading now consults the candidates of the roles a mixin composes,
and a Proxy receiver is FETCHed before that decision. This fixes Proxy::Watched's
`t/01-basic.t` (#22005).
