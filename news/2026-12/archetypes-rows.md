# `Metamodel::Archetypes` is answered by method-table rows

`Metamodel::Archetypes.new` and the flag methods of an archetypes object
(`Int.HOW.archetypes.nominal`) are rows of the method table instead of two
name gates in the method dispatcher. The object now matches rakudo's NQP
class: a flag reads `1` or `0` rather than `True`/`False`, and `augmentable`,
`composalizable`, `nominalish`, `inheritablish` and `composablish` exist
(ADR-11276 §9.228).
