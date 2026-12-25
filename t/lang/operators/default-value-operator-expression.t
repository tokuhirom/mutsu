use Test;

# Defaults that only combine constants and earlier parameters with operators.

plan 33;

for 1..2 -> $call {
    sub add($x, $y = $x + 1) { $y }
    is add(1), 2, "a sum (call $call)";
    is add(1, 9), 9, 'the given argument';
    sub two($x, $y = $x * 2, $z = $x + $y) { "$x $y $z" }
    is two(3), '3 6 9', 'a default that reads an earlier default';
    is two(3, 1), '3 1 4', 'one of them given';
    sub text($x, $s = $x ~ '-' ~ $x) { $s }
    is text('a'), 'a-a', 'a concatenation';
    sub cmp($x, $big = $x > 2) { $big }
    is-deeply cmp(3), True, 'a comparison';
    sub typed(Int $x, Int $y = $x div 2) { $y }
    is typed(9), 4, 'a typed parameter';
    dies-ok { sub bad(Int $x, Int $y = $x / 2) { $y }; bad(3) }, 'a default of the wrong type';
    sub range($x, $r = $x .. $x + 2) { $r.elems }
    is range(5), 3, 'a range';
    sub list($x, @l = [$x, $x + 1]) { @l.elems }
    is list(5), 2, 'an array';
}

my $outer = 10;
sub outer-read($x, $y = $x + $outer) { $y }
is outer-read(1), 11, 'a variable outside the routine';
$outer = 20;
is outer-read(1), 21, 'and its later value';

{
    $_ = "kept";
    sub f($x, $y = $x + 1) { $y }
    is f(1), 2, 'called where `$_` is set';
    is $_, 'kept', 'which stays';
}

class Num2 {
    has $.v;
    method Numeric { $.v }
    method Bridge { $.v }
}
sub converted($x, $y = $x.Numeric + 1) { $y }
is converted(Num2.new(v => 4)), 5, 'an object converted by a method';

sub fails($x, $y = $x + 1) { $y }
throws-like { fails('abc') + 1 }, X::Str::Numeric, 'an operator that fails';
is fails(1), 2, 'and the next call';

my $warned = '';
sub warns($x, $s = $x ~ 'b') { $s }
{
    CONTROL { when CX::Warn { $warned = .message; .resume } }
    is warns(Any), 'b', 'an undefined operand';
}
like $warned, /:i uninitialized/, 'warns';

sub deep($n, $m = $n - 1) { $n <= 0 ?? 0 !! 1 + deep($m) }
is deep(50), 50, 'recursion';

{
    multi infix:<+>(Num2 $a, $b) { "user {$a.v} $b" }
    sub user($x, $y = $x + 1) { $y }
    is user(Num2.new(v => 4)), 'user 4 1', 'a user operator';
}
sub counted($x) { once { $outer++ }; $x }
counted($_) for ^5;
is $outer, 21, 'a once runs once';
my @subs = (1, 2).map: { sub { once { $outer++ }; $outer } };
.() for |@subs, |@subs;
is $outer, 23, 'and once per clone';
