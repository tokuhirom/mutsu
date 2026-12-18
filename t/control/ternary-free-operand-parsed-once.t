use Test;
plan 8;
# An operand with no `??` that ends its expression is parsed once (#22586);
# everything that needs the looser levels still gets them.
sub counter { $++ }
is (counter() xx 3).join(','), '0,1,2', 'an anonymous state variable counts once per call';
is [1 + 2, (3 * 4)], [3, 12], 'operands closed by ) and ]';
my $x = 1 + 2;
is $x, 3, 'an assignment still parses';
my @l = 1, 2 Z 3, 4;
is @l.elems, 2, 'a list infix after the operand still parses';
is (1 ?? 'a' !! 'b'), 'a', 'a ternary still parses';
my $y = 0;
$y++ and $y++;
is $y, 1, 'a word logical after the operand still parses';
is { 5 + 5 }(), 10, 'an operand closed by }';
my $r = role { method m { 42 } };
is (1 but $r).m, 42, 'an anonymous role in an expression';
