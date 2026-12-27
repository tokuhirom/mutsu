# `.Supply` of a list nothing has read yet is read by its tap

`(1..4).map({ … }).Supply` and `Supply.from-list(gather { … })` ran the whole
source when the supply was made. The tap now pulls one element at a time, as
Rakudo's does: `last` or `done` in the tap stops the source, an endless list
works, and an exception in the source is the supply's `quit`.

Found on the way and fixed:

- `supply { … }.merge(…)` dropped the values of the block.
- `await $supply.map(…)` hung.
- `supply { whenever Supply.interval(…).head(3) { … } }` was done at once when
  it was read with `.list`, and never stopped when it was tapped.
- An exception of a `Supply.on-demand` producer leaves a `.tap` without a
  `quit` handler, and so does what the handler throws; one after the producer's
  own `done` or `quit` does not. A `last` in the tap ends the producer.
- `$seq eqv (1, 2)` read the Seq before it answered `False`, which also made
  `.unique(:with(&[eqv]))` over Seqs die.
- `Seq.new($iterator) xx 2` gave empty Seqs.
- `await` of a supply block over `.head(N)` of an interval answered `Nil`, a
  `LAST` phaser did not run under `await`, and a source whose quit a `QUIT`
  phaser handled left the `await` hanging.
