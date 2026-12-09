# `Junction.map` is a method row

`(1|2).map(*+1)` maps the junction as one item, as Rakudo's `Junction.map`
does. That answer came from a name check in both VM method opcodes; it is now
a row of `Junction` beside its `gist`, `raku`, `Str`, `sink` and `ACCEPTS`
(ADR-11276 §9.253). Behaviour is unchanged.
