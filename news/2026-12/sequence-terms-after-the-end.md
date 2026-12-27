# Lists after the end of a sequence

`(1 ... 3, (7, 8))` is `(1 2 3 (7 8))`: what stands after the end of a sequence
follows it unchanged. A list there was taken apart, `(1 ... 3, (7, 8), 9)` lost
the `7`, and `(1 ... 3, [5, 6], {a => 1})` never ended.
