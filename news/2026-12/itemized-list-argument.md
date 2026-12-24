# List routines read a list in a `$` variable as Rakudo does

With `my $r = 1..10`, `sum($r)` is 55, `max($r)` is 10, and `sort($r)` and
`any($r)` see the numbers instead of one Range. `max($list)` and `min($list)`
answer the list itself, and `unique`, `squish`, `repeated`, `classify` and
`categorize` take a list in a `$` variable as one element.
