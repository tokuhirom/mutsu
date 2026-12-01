use Test;

# A routine whose only stashed bodies are closure literals with a compiled
# body no longer mirrors every store into env (#19751): the closures read the
# routine's locals through their upvalues. These pin that every closure form
# still sees the routine's current values, before and after later stores.

plan 12;

sub whatever-tail() {
    my $s = '';
    for ^50 -> $i { $s ~= $i; $s ~= ',' }
    $s.substr(*-4);
}
is whatever-tail(), ',49,', 'a WhateverCode next to an accumulation';

sub block-sees-later-store() {
    my $x = 1;
    my $f = { $x * 10 };
    $x = 2;
    $f();
}
is block-sees-later-store(), 20, 'a block closure sees a store made after its creation';

sub pointy-writes-back() {
    my $n = 0;
    my $inc = -> $by { $n += $by };
    $inc(3);
    $inc(4);
    $n;
}
is pointy-writes-back(), 7, 'a pointy block writes the routine\'s local';

sub pointy-default-reads-outer() {
    my $s = 'a';
    my $f = -> $y = $s { $y };
    $s ~= 'b';
    $f();
}
is pointy-default-reads-outer(), 'ab', 'a pointy default reads the current outer value';

sub anon-sub-default-reads-outer() {
    my $base = 5;
    my $f = sub ($x = $base) { $x + 1 };
    $base = 9;
    $f();
}
is anon-sub-default-reads-outer(), 10, 'an anonymous sub\'s default reads the current outer value';

sub where-reads-outer() {
    my $limit = 3;
    my $f = sub ($x where * < $limit) { $x };
    $limit = 10;
    $f(5);
}
is where-reads-outer(), 5, 'a where clause reads the current outer value';

sub placeholder-block() {
    my $acc = '';
    my $f = { $acc ~= $^a };
    $f('x');
    $f('y');
    $acc;
}
is placeholder-block(), 'xy', 'a placeholder block appends to the routine\'s local';

sub param-seen-by-closure($p) {
    my $f = { $p + 1 };
    $f();
}
is param-seen-by-closure(41), 42, 'a closure reads the routine\'s parameter';

sub closure-returned() {
    my $count = 0;
    return { ++$count };
}
my $c = closure-returned();
$c(); $c();
is $c(), 3, 'an escaping closure keeps its own counter';

sub map-and-closure() {
    my $sum = 0;
    my @r = (1..4).map({ $sum += $_; $_ * 2 });
    my $f = { $sum };
    @r.sum + $f();
}
is map-and-closure(), 30, 'a map block and a closure share the routine\'s local';

sub nested() {
    my $outer = 'o';
    my $f = { my $inner = 'i'; -> { $outer ~ $inner } };
    $outer = 'O';
    $f()();
}
is nested(), 'Oi', 'a closure nested in a closure reads the current outer value';

sub gather-next-to-closure() {
    my $k = 2;
    my $f = { $k };
    my @g = gather { take $k * $_ for 1..3 };
    $k = 5;
    (@g.sum, $f()).join(',');
}
is gather-next-to-closure(), '12,5', 'a gather body (by name) next to a closure';
