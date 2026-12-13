# Which Seq methods iterate with pull-one is a row flag

Rakudo's `Seq.sum`, `.join`, `.min`, `.gist`, `.reduce`, `.classify` and the
QuantHash and Hash coercions walk the Seq's iterator with `pull-one` instead
of reifying it through the iterator's `push-all`, which a user iterator with
side effects can observe (#17628). mutsu kept that as a list of names in
`seq_body.rs`. The rows a `Seq` resolves those methods to now carry
`RowFlags::PULL_ONE`, and the consumption guard asks `seq_pulls_one`, as it
already asks `seq_consumes` and `seq_lazy_ok`. `Seq.gist` gets a row of its
own so the flag does not reach `List`, `Hash` or `Pair`. ADR-21132 slice 3,
part of #11276; behaviour is unchanged.
