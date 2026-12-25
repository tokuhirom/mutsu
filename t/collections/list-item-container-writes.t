use Test;

# The items of a list made from an array's elements are the elements' containers,
# so a write to one item reaches the array (#23183).
plan 29;


is-deeply ({ my @a=1,2; @a.head = 9; @a })().Array, [9, 2].Array;
is-deeply ({ my @a=1,2; @a.tail = 9; @a })().Array, [1, 9].Array;
is-deeply ({ my @a=1,2; @a.skip(1).head = 9; @a })().Array, [1, 9].Array;
is-deeply ({ my @a=1,2; @a.reverse.head = 9; @a })().Array, [1, 9].Array;
is-deeply ({ my @a=1,2; @a.grep(2).head = 9; @a })().Array, [1, 9].Array;
is-deeply ({ my @a=1,2; @a.skip(1).head++; @a })().Array, [1, 3].Array;
is-deeply ({ my @a=1,2; @a.reverse.head += 3; @a })().Array, [1, 5].Array;
is-deeply ({ my @a=1,2; @a.first(2) = 9; @a })().Array, [1, 9].Array;
is-deeply ({ my @a=1,2; @a.skip(1).first = 9; @a })().Array, [1, 9].Array;
is-deeply ({ my @a=1,2; (@a.skip(1).head) = 9; @a })().Array, [1, 9].Array;
is-deeply ({ my @a=1,2; my $x := @a.skip(1).head; $x = 9; @a })().Array, [1, 9].Array;
is-deeply ({ my @a=1,2; sub f($x is rw) { $x=9 }; f(@a.skip(1).head); @a })().Array, [1, 9].Array;
is-deeply ({ my @a=1,2; my \x = @a.rotate(1).head; x = 9; @a })().Array, [1, 9].Array;
is-deeply ({ my @a=1,2; @a.map({ $_ }).head = 9; @a })().Array, [9, 2].Array;
is-deeply ({ my @a=1,2; my $s = @a; $s.skip(1).head = 9; @a })().Array, [1, 9].Array;
is-deeply ({ my @a=1,2; @a.skip(1)[0] = 9; @a })().Array, [1, 9].Array;
is ({ my %h=a=>1; %h.values.head = 9; %h })().raku, '{:a(9)}';
is-deeply ({ my @a=1,2; @a.skip(1).tail = 9; @a })().Array, [1, 9].Array;
is-deeply ({ my @a=1,2; @a.pairs.head.value = 9; @a })().Array, [9, 2].Array;
is-deeply ({ my @a=1,2; .[0]++ for @a.rotor(2); @a })().Array, [2, 2].Array;
is-deeply ({ my @a=1,2; my @r = @a.rotor(2); @r[0][0] = 7; @a })().Array, [7, 2].Array;
is-deeply ({ my @a=1,2; my @r = @a.batch(2); @r[0][0]++; @a })().Array, [2, 2].Array;
is-deeply ({ my @a=1,2; my @r = @a.rotor(2); @a[0] = 5; @r })().Array, [(5, 2),].Array;
is-deeply ({ my @a=1,2; my $r = @a.rotor(2)[0]; $r[0] = 5; @a })().Array, [5, 2].Array;
is-deeply ({ my @a=1,2; @a.rotor(2).map({ .[0]++ }).eager; @a })().Array, [2, 2].Array;
is-deeply ({ my @a=1,2; @a.rotor(2).map(-> ($x is rw, $y) { $x++ }).eager; @a })().Array, [2, 2].Array;
is-deeply ({ my @a=1,2; my $r=0; for @a.rotor(2) -> @p { @p[0]++ }; @a })().Array, [2, 2].Array;
is-deeply ({ my @a=1,2; for @a X 5 -> ($x is rw, $y) { $x++ }; @a })(), [2, 3];
is-deeply ({ my @a=1,2; .++ for @a.duckmap({ $_ }); @a })(), [2, 3];
