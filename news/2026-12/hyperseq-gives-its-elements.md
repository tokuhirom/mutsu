# A HyperSeq or RaceSeq gives its elements where a list does

`@a[0, 1] = (1, 2).hyper`, `Array.new((1, 2).hyper)`, `Set.new(...)`,
`constant @c = ...` and several others stored the whole `HyperSeq` (or
`RaceSeq`) as one element. They now take its elements, as rakudo does.
Two of them also compare with `eqv` by their elements.
