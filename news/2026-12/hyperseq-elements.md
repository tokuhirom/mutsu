# A HyperSeq or RaceSeq gives its elements to whatever iterates it

`sum((1, 2, 3).hyper)` answered `3` instead of `6`: `sum`, `max`, `sort`, `set`,
`any`, `|`, `»+»`, `∈`, `append`, a slice and a `*@x` parameter took the whole
sequence as one item, and `(1, 2, 3).hyper[0, 2]` was `Nil`. They read its
elements now. `next` and `last` work in the block of `hyper.map` and `race.grep`;
`last` ends the sequence, whatever later batches produced. (#24183)
