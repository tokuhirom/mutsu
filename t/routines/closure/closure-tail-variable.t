# A block whose value is one of its own variables hands out the variable, also
# when a conditional chooses it and the block's code is compiled (ADR-22989).
use Test;

plan 25;

my &plain = -> $x { my $y = $x * 2; $y = $y + 1; $y };
my &chosen = -> $x { my $z = $x * 2; $z = $z + 1; $z > 5 ?? $z !! $x + 1 };
my &either = -> $x { my $a = $x + 1; my $b = $x - 1; $x > 5 ?? $a !! $b };
my &nested = -> $x { my $z = $x * 2; $x > 5 ?? ($x > 7 ?? $z !! -1) !! $z + 1 };
my &branch = -> $x { my $z = $x * 2; if $x > 5 { $z } else { $x } };
my &typed = -> $x { my Int $z = $x * 2; $z };
my &text = -> $x { my $s = "n$x"; $s = $s ~ '!'; $s };

is (^200).map({ plain(3) }).unique, (7,), 'the variable alone';
is (^200).map({ chosen($_ % 2 ?? 3 !! 1) }).unique, (2, 7), 'chosen by ?? !!';
is (^200).map({ either($_ % 2 ?? 9 !! 1) }).unique, (0, 10), 'one of two variables';
is (^300).map({ nested($_ % 3 * 4) }).unique, (1, 9, 16), 'a conditional in a conditional';
is (^200).map({ branch($_ % 2 ?? 9 !! 1) }).unique, (1, 18), 'chosen by if';
is (^200).map({ typed(4) }).unique, (8,), 'a typed variable';
is (^200).map({ text(4) }).unique, ('n4!',), 'a string';

# The value is a container, a new one for each call.
is plain(3).VAR.^name, 'Scalar', 'a container';
is chosen(3).VAR.^name, 'Scalar', 'chosen by ?? !!, too';
is chosen(1).VAR.^name, 'Int', 'the other arm is a value';
lives-ok { plain(3) = 9 }, 'which can be assigned to';
is plain(3), 7, 'and the next call starts anew';
my $r := chosen(3);
my $s := chosen(3);
$r = 'other';
is $r, 'other', 'a bound result is a variable';
is $s, 7, 'not shared with another call';
is chosen(3), 7, 'nor with a later one';
my $t := typed(4);
throws-like { $t = 'x' }, X::TypeCheck::Assignment, 'a typed variable keeps its type';
$t = 5;
is $t, 5, 'and takes a value of it';

# Copies.
my @got = (1, 3, 9).map(&chosen);
is @got, (2, 7, 19), 'as a .map block';
@got[1]++;
is @got, (2, 8, 19), 'whose results are the elements';
is chosen(3) + chosen(3), 14, 'in arithmetic';
my $copy = chosen(3);
$copy++;
is $copy, 8, 'assigned to a variable';
is (3, 1, 2).sort(-> $x { my $k = $x * -1; $k < 0 ?? $k !! 0 }), (3, 2, 1), 'as a sort key';
is (1..100).reduce(-> $a, $b { my $c = $a + $b; $c > 10 ?? $c !! $c }), 5050, 'as a reducer';
my &deep = -> $n { my $v = $n; $n > 0 ?? deep($n - 1) + $v !! $v };
is deep(50), 1275, 'recursive';
my $big = 2 ** 62;
is plain($big), 2 ** 63 + 1, 'an Int that grows past 64 bits';
