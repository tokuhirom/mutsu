use Test;

# The Lists `.rotor` and `.batch` cut from an array hold its containers, so a write to an item
# of one reaches the array.
plan 23;

{ my @a = 1, 2, 3; .[0]++ for @a.rotor(2); is-deeply @a, [2, 2, 3], 'rotor, .[0]++' }
{ my @a = 1, 2, 3; .[0]++ for @a.batch(2); is-deeply @a, [2, 2, 4], 'batch, .[0]++' }
{ my @a = 1, 2, 3; for @a.batch(2) { .[0] = 7 }; is-deeply @a, [7, 2, 7], 'batch, .[0] = 7' }
{ my @a = 1, 2, 3; for @a.rotor(2) { .[1] += 5 }; is-deeply @a, [1, 7, 3], 'rotor, .[1] += 5' }
{ my @a = 1, 2, 3; .[0]++ for @a.rotor(2, :partial); is-deeply @a, [2, 2, 4], 'rotor, :partial' }
{ my @a = 1, 2, 3; .[0]++ for @a.rotor(1 => 1); is-deeply @a, [2, 2, 4], 'rotor with a gap' }
{ my @a = 1, 2, 3; .[0]++ for @a.rotor(2 => -1); is-deeply @a, [2, 3, 3], 'rotor with an overlap' }
{ my @a = 1, 2, 3; for @a.rotor(2) -> $p { $p[0]++ }; is-deeply @a, [2, 2, 3], '-> $p, $p[0]++' }
{ my @a = 1, 2, 3; for @a.rotor(2) -> @p { @p[0] = 9 }; is-deeply @a, [9, 2, 3], '-> @p, @p[0] = 9' }
{ my @a = 1, 2, 3; for @a.batch(2) -> @p { @p[0]-- }; is-deeply @a, [0, 2, 2], '-> @p, @p[0]--' }
{ my @a = 1, 2, 3; for @a.rotor(2) -> @p { @p[1] += 5 }; is-deeply @a, [1, 7, 3], '-> @p, @p[1] += 5' }
{ my @a = 1, 2, 3; for @a.rotor(2) -> ($x is rw, $y) { $x = 9 }; is-deeply @a, [9, 2, 3], '-> ($x is rw, $y)' }
{ my @a = 1, 2, 3; for @a.batch(2) -> ($x is rw, $y?) { $x = 5 }; is-deeply @a, [5, 2, 5], 'batch, -> ($x is rw, $y?)' }
{ my @a = 1, 2, 3; @a.rotor(2)[0][0] = 9; is-deeply @a, [9, 2, 3], 'rotor, a subscript as the target' }
{ my @a = 1, 2, 3; @a.batch(2)[1][0] = 9; is-deeply @a, [1, 2, 9], 'batch, a subscript as the target' }
{ my @a = 1, 2, 3; @a.rotor(2)[0][0]++; is-deeply @a, [2, 2, 3], 'rotor, a subscript stepped' }
{ my @a = 1, 2, 3; for @a.values.rotor(2) { .[0] = 5; .[1] = 6 }; is-deeply @a, [5, 6, 3], '.values.rotor' }
{ my @a = 1, 2, 3; .[0]++ for @a.reverse.rotor(2); is-deeply @a, [1, 2, 4], '.reverse.rotor' }
{ my @a = 1, 2, 3; .[0]++ for @a.skip(1).batch(2); is-deeply @a, [1, 3, 3], '.skip.batch' }

# A reader sees what it did.
{ my @a = 1, 2, 3; is-deeply @a.rotor(2).List, ((1, 2),), 'rotor, read' }
{ my @a = 1, 2, 3; is-deeply @a.batch(2).List, ((1, 2), (3,)), 'batch, read' }
{ my @a = 1, 2, 3; my @r; for @a.rotor(2) -> @p { @r.push: @p.sum }; is-deeply @r, [3], '-> @p, read' }
{ my @a = 1, 2, 3; my @r; for @a.batch(2) -> ($x, $y?) { @r.push: $x }; is-deeply @r, [1, 3], '-> ($x, $y?), read' }
