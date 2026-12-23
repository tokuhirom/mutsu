use Test;

# A pointy, placeholder or WhateverCode body with a `my` scalar runs on the
# light closure call (ADR-23196 C0). Each call has to see variables of its own
# and leave its caller's alone, whatever they are called.

plan 34;

my $c = 3;
my &sum = -> $a, $b { my $x = $a + $b; $x };
is (sum($_, 1) for ^4).join(','), '1,2,3,4', 'the declared scalar is the value';
my &cap = -> $a, $b { my $x = $a + $b; $x + $c };
is (cap($_, 1) for ^4).join(','), '4,5,6,7', 'beside a captured variable';
$c = 10;
is cap(1, 1), 12, 'the capture is read live';

# The caller's own variable of the same name.
sub caller-x() {
    my $x = 'mine';
    my @got = (sum($_, 1) for ^3);
    $x ~ @got.join
}
is caller-x(), 'mine123', "the caller's untyped \$x is untouched";
sub caller-typed() {
    my Int $x = 5;
    my &bang = -> $s { my $x = $s ~ '!'; $x };
    my $r = bang("a") ~ bang("b");
    my $refused = !(try { $x = 'no'; True });
    "$r $x $refused"
}
is caller-typed(), 'a!b! 5 True', "the caller's type constraint stays, and does not reach in";
sub caller-cell() {
    my $x = 1;
    my &bump = { $x++ };
    my &own = -> $v { my $x = $v * 100; $x };
    bump(); my $r = own(2); bump();
    "$x $r"
}
is caller-cell(), '3 200', "the caller's captured \$x stays its own";
sub caller-readonly($x) {
    my &own = -> $v { my $x = $v; $x = $x + 1; $x };
    my $r = own(1) + own(2);
    "$x $r"
}
is caller-readonly(7), '7 5', "a readonly \$x of the caller does not make the body's readonly";
sub param-stays-readonly($x) {
    my &own = -> $v { my $x = $v; $x };
    own(1);
    my &set = { $x = 9 };
    (try { set(); 'written' }) // 'refused'
}
is param-stays-readonly(7), 'refused', "and the caller's stays readonly afterwards";

# Assignment after the declaration.
my &re = -> $a { my $x = $a; $x = $x + 1; $x = $x * 2; $x };
is (re($_) for 1..3).join(','), '4,6,8', 'reassigned in the body';
my &late = -> $a { my $x; $x = $a; $x };
is (late($_) for 1..3).join(','), '1,2,3', 'declared without an initializer';
my &unset = -> $a { my $x; $x };
nok unset(1).defined, 'an unset scalar is undefined';
is unset(1).^name, 'Any', '... the Any type object';
my &two = -> $a { my ($x, $y) = $a, 1; $x - $y };
is (two($_) for 1..3).join(','), '0,1,2', 'a declared list of two';
my &chain = -> $a { my $x = $a + 1; my $y = $x * 2; my $z = $y - $x; $z };
is (chain($_) for 1..3).join(','), '2,3,4', 'three in a row';

# Values that are not plain numbers.
my &nil = -> $a { my $x = $a; $x };
is nil(Nil).^name, 'Any', 'Nil resets to Any';
is nil(Int).^name, 'Int', 'a type object is kept';
my @arr = 1, 2, 3;
my &ar = -> $a { my $x = $a; $x.elems };
is ar(@arr), 3, 'an array argument';
my &same = -> $a { my $x = $a; $x };
same(@arr).push(4);
is @arr.elems, 4, 'and it is the same array';
is-deeply (same((1, 2)), same({ a => 1 })).raku, ($(1, 2), ${ a => 1 }).raku, 'a list and a hash are itemized';

# The value handed out is a container of that call alone.
my $r1 := sum(1, 2);
my $r2 := sum(3, 4);
$r1 = 40;
is "$r1 $r2", '40 7', 'each call hands out its own container';
is sum(1, 2), 3, 'which the next call does not see';

# Control flow in the body.
my &cond = -> $a { my $x = $a > 1 ?? 'big' !! 'small'; if $x eq 'big' { $x ~ '!' } else { $x } };
is (cond($_) for 1..3).join(','), 'small,big!,big!', 'a conditional initializer and an if';
my &inner = -> $a { my $r = 0; if $a { my $x = $a * 2; $r = $x }; $r };
is (inner($_) for 0, 1, 2, 0).join(','), '0,2,4,0', 'a my inside an if';
my &inexpr = -> $a { ($a && (my $x = $a)); $x };
is (inexpr($_) // 'undef' for 5, 0, 6).join(','), '5,undef,6', 'a my a jump can pass over';

# A placeholder block, `.map`, and values passed as callbacks.
my &ph = { my $x = $^a * 2; $x + $^b };
is (ph($_, 1) for 1..3).join(','), '3,5,7', 'placeholders';
is (1..4).map(-> $v { my $x = $v * $v; $x }).join(','), '1,4,9,16', '.map';
sub apply(&f, $v) { my $x = 'outer'; f($v) ~ $x }
is apply(-> $v { my $x = $v; $x }, 1), '1outer', 'called through a parameter';
is (3, 1, 2).sort(-> $a, $b { my $o = $b <=> $a; $o }).join, '321', 'a comparator';

# Recursion and exceptions.
my &fact;
&fact = -> $n { my $m = $n - 1; $n < 2 ?? 1 !! $n * fact($m) };
is fact(6), 720, 'recursion keeps a scalar per call';
my &dies = -> $a { my $x = 10 % $a; $x };
sub guarded($d) { my $x = 'kept'; my $r = (try dies($d).Str) // 'died'; "$r $x" }
is (guarded(3), guarded(0), guarded(4)).join('|'), '1 kept|died kept|2 kept', 'an exception out of the body';

# A user operator the body reaches, which has its own `$x`.
class V { has $.n }
multi sub infix:<+>(V $l, V $r) { my $x = $l.n; $x = $x + $r.n; V.new(n => $x) }
my &uo = -> $a, $b { my $x = $a + $b; my $y = $x + $b; $y.n };
is (uo(V.new(n => 1), V.new(n => 2)) for ^2).join(','), '5,5', "a user infix with its own \$x";

# Typed, bound and sigilless declarations.
my &ty = -> $a { my Int $x = $a; $x + 1 };
is ty(1), 2, 'a typed my';
throws-like { ty('s') }, X::TypeCheck::Assignment, 'which checks its value';
my &tm = -> $a { my \y = $a + 1; y * 2 };
is (tm($_) for 1..3).join(','), '4,6,8', 'a sigilless term';
