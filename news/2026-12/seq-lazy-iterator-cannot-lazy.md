# A Seq over a lazy iterator refuses eager methods instead of hanging

`Seq.new($it)` where `$it.is-lazy` is true used to hang on any method that
reads every element: `.elems`, `.sort`, `.sum`, `.Set`, `.minmax`, `.tail`,
and also on `.List`, `.list` and `.raku`. The Seq's consumption guard now
hands such a receiver to the lazy lane as a stream over the iterator
(ADR-21132 D3), the same `LazyList` a `.map` over it already became. The
eager methods raise `X::Cannot::Lazy` as Rakudo's do, `.List`, `.Array` and
`.list` stay lazy, `.Str` and `.join` answer `...`, and `.raku` renders a
prefix marked `.lazy.Seq`. `.iterator` still hands out the iterator itself.
