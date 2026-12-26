# The block of `{ ... } for LIST` is the loop's own

`{ NEXT ...; LAST ... } for LIST` never ran its loop phasers, and a `state`
variable of the block started again on each pass where the loop gives a value.
Both forms of `for` now make the same loop. Placeholders of a phaser written
over a bare statement (`LEAVE say $^a`) are parameters of the block around it,
and a list that runs out in the middle of `for 1..3 { $^a, $^b }` is refused.
