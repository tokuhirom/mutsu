# A `my` in a loop's condition gives an outer variable of its name back

In `my $x = 77; for ^2 { while (my $x = f) < 3 { } }` the inner `$x` belongs to
the body of the `for`. After the loops, `EVAL '$x'` and other reads by name
still saw it, and the outer variable's type was lost or checked against the
inner one's values. The same holds for `until`, `repeat` and `loop (...)`, and
for a loop written inside a condition.
