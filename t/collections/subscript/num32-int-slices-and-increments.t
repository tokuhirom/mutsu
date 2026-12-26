use v6;
use Test;

# A slice of a native array by a Range is a native array of its own, also in a
# scalar, and a `num32` element is rounded whatever stores it.

plan 11;

my int @a = 1, 2, 3;
my $s = @a[^2];
ok $s.WHAT === array[int], 'the slice in a scalar keeps the type';
ok $s eqv array[int].new(1, 2), 'and is that array';
@a[^2].map({ $_++ }).eager;
is-deeply @a.List, (1, 2, 3), 'its elements are its own';
@a[0, 1].map({ $_++ }).eager;
is-deeply @a.List, (2, 3, 3), 'a slice by a list names the elements';

my num32 @n = 1.6e0;
@n[0]++;
is-deeply @n[0], 2.5999999046325684e0, '++ of an element';
@n[0] = 1.6e0;
$_++ for @n;
is-deeply @n[0], 2.5999999046325684e0, '++ of the topic';
my num32 $x = 1.6e0;
$x++;
is-deeply $x, 2.5999999046325684e0, '++ of a variable';
class C { has num32 $.a = 1.6e0; method step { $!a++; $!a } }
is-deeply C.new.step, 2.5999999046325684e0, '++ of an attribute';

sub raw(\x) { x }
my @m = [1, 2], [3, 4];
is-deeply ((0, 1), (1, 0)).map({ raw(@m.AT-POS(|$_)) }).List, (2, 3), 'AT-POS with spread indices as an argument';

try { Inf.Int.sink; CATCH { default { ok .target === Int, 'the target of a refused conversion is the type' } } }
my @b = 1, 2;
is-deeply circumfix:<[ ]>(@b), [1, 2], 'circumfix:<[ ]> takes a list apart';
