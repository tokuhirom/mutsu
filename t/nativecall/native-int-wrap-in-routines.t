use Test;

# Where an expression of native integers declared around a routine wraps, and
# the calls and prefixes that do (#25837). What rakudo 2026.11 answers.

plan 40;

constant MAX = 9223372036854775807;
constant MIN = -9223372036854775808;
constant BIG = 9223372036854775808;

{
    my int $v = MAX;
    sub f { $v + 1 }
    is f, MIN, 'a sub reads a native variable declared before it';
    sub g { sub h { $v + 1 }; h }
    is g, MIN, '... from a sub in a sub';
    sub in-block { my $r; { $r = $v + 1 }; $r }
    is in-block, MIN, '... from a block in it';
    my &j = sub { $v + 1 };
    is j(), MIN, '... an anonymous sub too';
    sub k($x) { $v + $x }
    is k(1), BIG, 'an Int operand makes it an Int addition';
}
{
    my int $v = 2;
    sub f { $v **= -1 }
    f;
    is $v, 0, 'a negative power assigned in a sub';
    $v = 2;
    sub g { $v = $v ** -1 }
    g;
    is $v, 0, '... and written out';
}
sub outer(int $v) { sub inner { $v + 1 }; inner }
is outer(MAX), MIN, 'a native parameter of the routine around';

# A variable of the same name is another one.
{
    my int $v = 9;
    sub a($v) { $v + 1 }
    is a(MAX), BIG, 'a parameter hides it';
    sub b { my $v = MAX; $v + 1 }
    is b, BIG, 'a variable of the sub';
    sub c { our $v = MAX; $v + 1 }
    is c, BIG, 'an our variable';
    sub d(($v, $x)) { $v + 1 }
    is d((MAX, 1)), BIG, 'a parameter of a nested signature';
    sub e((:$v, *%r)) { $v + 1 }
    is e({ v => MAX }), BIG, '... a named one';
    sub f { my $r; for MAX -> $v { $r = $v + 1 }; $r }
    is f, BIG, 'a loop variable in a sub';
    sub g { $^v + 1 }
    is g(MAX), BIG, 'a placeholder';
    sub h { my ($v, $x) = MAX, 1; $v + 1 }
    is h, BIG, 'a list declaration';
    my $r;
    for MAX -> $v { $r = $v + 1 }
    is $r, BIG, 'a loop variable beside the native one';
    for (MAX, 1) -> $v, $x { $r = $v + 1 }
    is $r, BIG, '... one of two';
    for MAX -> $v is copy { $r = $v + 1 }
    is $r, BIG, '... a copy';
    $v = MAX;
    is $v + 1, MIN, 'the native one is back after the loop';
    is (-> ($v, $x) { $v + 1 })((MAX, 1)), BIG, 'a nested signature of a block';
}

# The routine of an operator, called by name.
{
    my int $i = MAX;
    my int $five = 5;
    is infix:<+>($i, 1), MIN, 'infix:<+>';
    is infix:<->($i, -2), -MAX, 'infix:<->';
    is infix:<*>($i, 2), -2, 'infix:<*>';
    is infix:<**>($five, -2), 0, 'infix:<**>';
    is infix:<+>(|($i, 1)), BIG, 'a flattened list has no native integers';
}
{
    my int $i = MAX;
    my sub infix:<+>($a, $b) { 'mine' }
    is infix:<+>($i, 1), 'mine', 'a sub of that name';
}
{
    my int $m = -MAX - 1;
    is -$m, MIN, 'the negation of the smallest int';
    is -$m + 1, -MAX, '... as an operand';
    is -($m + 0), MIN, '... of an expression';
    is -(-$m), BIG, 'a second one is an Int negation';
    my $x = $m;
    is -$x, BIG, 'an Int variable';
    is ($m, 1).map(-> int $n { -$n }).List, (MIN, -1), 'in a block';
}
{
    my uint $v = 3;
    my uint $w = 41;
    is $v ** $w, -420491770248316829, 'a power of two uints wraps as an int';
    my uint $max = 18446744073709551615;
    is -$max, 1, 'the negation of a large uint';
    $w = 4;
    is $v ** $w, 81, 'a small power';
}
{
    my int $n = MAX;
    sub plus { $n = $n + 1; $n }
    is plus, MIN, 'an assignment of the sum to the variable itself';
    sub back { $n -= 1; $n }
    is back, MAX, '-= in a sub';
    sub twice { $n *= 2 }
    is twice, -2, 'the answer of *=';
    my int $seven = 7;
    my int $two = 2;
    sub half { $seven = $seven div $two; $seven }
    is half, 3, 'div';
}
