# Smartmatching against a Set, Bag or Mix coerces the topic

`$topic ~~ $set` now coerces the topic with `.Set` (`.Bag` for a Bag, `.Mix`
for a Mix) and compares the results, as rakudo's `Setty`/`Baggy`/`Mixy.ACCEPTS`
do. A Hash or Pair topic used to answer False for any QuantHash, and a list topic
for a Bag or Mix: `{a => 1, b => 1} ~~ set <a b>` and `[1, 1] ~~ bag(1, 1)` are
now True. ProblemSolver's `found-everything` check passes again.
