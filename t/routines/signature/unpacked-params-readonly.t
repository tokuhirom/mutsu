use Test;

# A parameter is read-only without `is rw`, `is copy` or `is raw`, also one that a sub-signature
# unpacks and one an `if`, `else` or `while` block binds; `<->` makes each of them writable.
plan 40;

dies-ok { for (1, 2), (3, 4) -> ($x, $y) { $x = 9 } }, 'for, ($x, $y), $x = 9';
dies-ok { for (1, 2), (3, 4) -> ($x, $y) { $x++ } }, 'for, ($x, $y), $x++';
dies-ok { for (1, 2), (3, 4) -> ($x, $y) { --$y } }, 'for, ($x, $y), --$y';
dies-ok { for (1, 2), (3, 4) -> ($x, $y) { $x += 1 } }, 'for, ($x, $y), $x += 1';
dies-ok { for [1, 2], [3, 4] -> [$x, $y] { $x = 9 } }, 'for, [$x, $y]';
dies-ok { for ((1, (2, 3)),) -> ($x, ($y, $z)) { $y = 9 } }, 'for, a nested pattern';
dies-ok { for ((1, 2), (3, 4)) -> [$x, $y], [$z, $w] { $w = 9 } }, 'for, two patterns';
dies-ok { for (a => 1), (b => 2) -> (:$key, :$value) { $value = 9 } }, 'for, (:$key, :$value)';
dies-ok { for (a => 1), (b => 2) -> (:key($k), :value($v)) { $v = 9 } }, 'for, (:key($k), :value($v))';
dies-ok { for ((1, 2),) -> ($x, $y) { my $c = { $x = 9 }; $c() } }, 'for, a write in a closure';
dies-ok { given (1, 2) -> ($x, $y) { $x = 9 } }, 'given, ($x, $y)';
dies-ok { given (1, 2) -> ($x, $y) { $x++ } }, 'given, $x++';
dies-ok { with (1, 2) -> ($x, $y) { $x = 9 } }, 'with, ($x, $y)';
dies-ok { if 1 -> $x { $x = 9 } }, 'if, $x = 9';
dies-ok { if 1 -> $x { $x++ } }, 'if, $x++';
dies-ok { if 0 { } elsif 2 -> $x { $x = 9 } }, 'elsif';
dies-ok { if 0 { } else -> $x { $x = 9 } }, 'else';
dies-ok { unless 0 -> $x { $x = 9 } }, 'unless';
dies-ok { while 1 -> $x { $x = 9; last } }, 'while';
dies-ok { until 0 -> $x { $x++; last } }, 'until';

{ my @r; for (1, 2), (3, 4) -> ($x is copy, $y) { $x++; @r.push: $x }; is-deeply @r, [2, 4], 'is copy' }
{ my @a = [1, 2], [3, 4]; for @a -> ($x is rw, $y) { $x++ }; is-deeply @a, [[2, 2], [4, 4]], 'is rw' }
{ my @a = [1, 2], [3, 4]; for @a <-> ($x, $y) { $x = 9 }; is-deeply @a, [[9, 2], [9, 4]], '<-> ($x, $y)' }
{ my @a = [1, 2], [3, 4]; for @a <-> [$x, $y] { $y++ }; is-deeply @a, [[1, 3], [3, 5]], '<-> [$x, $y]' }
{ my @a = [1, [2, 3]],; for @a <-> ($x, [$y, $z]) { $z = 9 }; is-deeply @a, [[1, [2, 9]],], '<->, a nested pattern' }
{ my @a = {a => 1},; for @a <-> (:$a) { $a = 9 }; is-deeply @a, [{a => 9},], '<-> (:$a)' }
{ my @a = [1, 2], [3, 4]; for @a <-> [$x, $y], [$z, $w] { $z = 9 }; is-deeply @a, [[1, 2], [9, 4]], '<->, two patterns' }
{ my $v = 1; while $v -> $x is copy { $x = 9; last }; is $v, 1, 'while, is copy' }
{ my $v = 1; while $v -> $x is rw { $x = 9; last }; is $v, 9, 'while, is rw' }
{ my $v = 1; if $v -> $x is rw { $x++ }; is $v, 2, 'if, is rw' }

# An outer variable of the same name stays writable.
{ my $x = 5; try { for ((1, 2),) -> ($x, $y) { $x = 9 } }; $x = 4; is $x, 4, 'after a refused write in for' }
{ my $x = 5; try { if 1 -> $x { $x = 9 } }; $x = 4; is $x, 4, 'after a refused write in if' }
{ my $x = 5; try { while 1 -> $x { $x = 9 } }; $x = 4; is $x, 4, 'after a refused write in while' }
{ my $x = 5; for 1..2 { for ((1, 2),) -> ($x, $y) { last }; $x++ }; is $x, 7, 'after last' }
{ my $x = 5; my sub f { given (1, 2) -> ($x, $y) { return 3 } }; f; $x++; is $x, 6, 'after return' }
{ my $x = 1; my sub g { $x++ }; for (1, 2), (3, 4) -> ($x, $y) { g }; is $x, 3, 'a routine that writes it, called from the block' }
{ my $x = 1; my sub g { $x = 7 }; given (1, 2) -> ($x, $y) { g }; is $x, 7, 'the same, given' }
{ my $r; if 1 -> $x { { my $x = 3; $x++; $r = $x } }; is $r, 4, 'an inner declaration of the name' }
{ my @r; for (1, 2), (3, 4) -> ($x, $y) { my $z = $x; $z++; @r.push: $z }; is-deeply @r, [2, 4], 'a copy of the parameter' }
{ my @c; for (1, 2), (3, 4) -> ($x, $y) { @c.push: { $x + $y } }; is-deeply @c.map({ $_() }).List, (3, 7), 'closures over the parameters' }
