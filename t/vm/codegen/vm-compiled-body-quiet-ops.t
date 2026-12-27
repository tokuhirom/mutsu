use Test;

# The ops of a compiled body that only move values run in one loop; an operand
# that loop does not take goes back to the op's own code, with the same answer.

plan 17;

# `$A` changes its kind after the body was compiled for a List.
sub walk($n, @more) {
    my @base = 10, 20, 30;
    my &f = -> $A, $j { $A[0] + @base[$j mod 3] * 2 - $A[1] };
    my $sum = 0;
    $sum += f((5, 1), $_) for ^$n;
    $sum, |@more.map({ f($_, 1) })
}
is-deeply walk(300, [[7, 2], (7, 2), (7.5, 2), (1e0, 2)]), (13200, 45, 45, 45.5, 39e0),
    'Array, Rat and Num elements after a List of Int';

# An element that is a container or missing.
my $cell = 3;
sub first-of($n, *@lists) {
    my &f = -> $A, $j { my $x = $A[$j]; $x // 'none' };
    f((1, 2), 0) for ^$n;
    @lists.map({ f($_, 1) }).List
}
is-deeply first-of(300, $(1, $cell), $(1, Nil), $(1,), $(1, 'b')), (3, 'none', 'none', 'b'),
    'a container, a Nil, a miss and a string';

# Integers leaving the machine word, and a zero divisor.
sub grow($n, $a, $b) {
    my &f = -> $x, $y { ($x + $y) * $y - $x };
    f($_, 2) for ^$n;
    f($a, $b)
}
is grow(300, 2 ** 62, 2 ** 62), (2 ** 63) * 2 ** 62 - 2 ** 62, 'a sum and a product over 64 bits';
is grow(300, -7, 3), -5, 'negative operands';

sub parts($n, $a, $b) {
    my &f = -> $x, $y { ($x div $y, $x mod $y) };
    f($_, 3) for ^$n;
    f($a, $b)
}
is-deeply parts(300, -7, 3), (-3, 2), 'div and mod round down';
is-deeply parts(300, 7, -3), (-3, -2), 'also by a negative divisor';
throws-like { parts(300, 1, 0) }, X::Numeric::DivideByZero, 'div by zero still throws';

# A captured array that grows and is rebound between calls.
sub captured($n) {
    my @w = 1, 2, 3;
    my &f = -> $i { @w[$i] + $i };
    f($_ % 3) for ^$n;
    my @got = f(2);
    @w.push(40);
    @got.push: f(3);
    @w = 9, 8;
    @got.push: f(1);
    @got.List
}
is-deeply captured(300), (5, 43, 9), 'the captured array as it is now';

# Branches between quiet ops.
sub branchy($n) {
    my @w = 1, 2, 3, 4;
    my &f = -> $A, $i { $i %% 2 ?? $A[0] + @w[$i] !! $A[1] - @w[$i] };
    my $s = 0;
    $s += f((100, 1000), $_ % 4) for ^$n;
    $s
}
is branchy(400), 219800, 'both sides of a conditional';

# An error in the middle leaves nothing behind.
sub dies-once($n) {
    my &f = -> $A, $i { $A[0] + $A[1] * $i };
    f((1, 2), $_) for ^$n;
    my $r = try f((1, 'x'), 2);
    $r // 'failed', f((1, 2), 5)
}
is-deeply dies-once(300), ('failed', 11), 'the call after one that died';

# A subscript operator of the user's, declared in a scope that calls the body.
{
    my &f = -> $A, $i { $A[$i] };
    f((1, 2), 0) for ^300;
    class Odd is List { method AT-POS($i) { "odd $i" } }
    is f(Odd.new, 1), 'odd 1', 'a List subclass answers its own AT-POS';
}

# Lists read while other threads replace what the closure captures.
{
    my @w = ^50;
    my &f = -> $A, $i { $A[0] + @w[$i] };
    f((1, 2), $_ % 50) for ^300;
    my @p = (^4).map: { start { my $s = 0; $s += f((1, 2), $_ % 50) for ^2000; $s } };
    is-deeply (await @p).List, (51000 xx 4).List, 'the same body on four threads';
}

# Nested calls of the same body.
sub fact-list($n) {
    my &f = -> $A, $k { $k == 0 ?? $A[0] !! f(($A[0] * $k, 0), $k - 1) };
    f((1, 0), 5) for ^300;
    f((1, 0), $n)
}
is fact-list(20), [*] 1..20;
is fact-list(25), [*] 1..25;

# Elements, spans and new lists in one body, with operands that change kind.
sub rounds($n, *@last) {
    my &f = -> $A, $j {
        $A[2], $A[0] + $A[1], (BEGIN [10, 20])[$j mod 2], $A[1]
    };
    my $h = (1, 2, 3, 4);
    $h = f($h, $_) for ^$n;
    $h.list, |@last.map({ f($_, 1) })
}
is-deeply rounds(300, $(1, 2, 3), $[4, 5, 6], $(1.5, 2, 'x')),
    ((10, 4476, 20, 4456), (3, 3, 20, 2), (6, 9, 20, 5), ('x', 3.5, 20, 2)),
    'a List, an Array and mixed elements';

# A user's subscript operator takes over a body that was compiled before it.
{
    my &f = -> $A, $i { $A[$i] + $A[0] };
    f((1, 2), 1) for ^300;
    class Shifted { has @.items }
    multi sub postcircumfix:<[ ]>(Shifted $s, $i) { $s.items[$i + 1] }
    my &g = -> $A, $i { $A[$i] + $A[0] };
    g((1, 2), 1) for ^300;
    is g(Shifted.new(items => (5, 6, 7)), 1), 13, 'the operator of the scope';
    is f((1, 2), 1), 3, 'a plain list is not its business';
}
