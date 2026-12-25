# `@$s` keeps a hyper sequence readable

`@$s` and `@($s)` cache a `HyperSeq` or `RaceSeq` in `$s`, as in Rakudo, so it
can be read again. They used to take its one iterator, as an explicit `.list`
still does, and the next read threw `X::Seq::Consumed` (#24310).
