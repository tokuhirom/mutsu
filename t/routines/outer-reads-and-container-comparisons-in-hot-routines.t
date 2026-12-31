use Test;

# `$OUTER::x`, and a routine's `@_` read in one of its blocks, name the scopes
# around the reading code (#15786). They see the current value of a variable
# that a routine holds, however the reading block is run.

plan 24;

use MONKEY-SEE-NO-EVAL;

sub run-it(&c) { my $x = 'callee'; c() }

{
    sub f() { my $x = 1; my $b = { my $x = 2; $OUTER::x }; $x = 5; $b() }
    is f(), 5, 'a block called in place sees a later store';
    sub g() { my $x = 1; my $b = { my $x = 2; $OUTER::x }; $x++; run-it $b }
    is g(), 2, 'a block another routine calls does not see that routine';
    sub h($n) { my $x = $n; -> { my $x = 'in'; $OUTER::x } }
    my @c = h(1), h(2);
    is @c.map({ $_() }), (1, 2), 'a returned block keeps its own scope';
    sub k() { my $x = 1; for ^3 { my $x = 9; $OUTER::x += 1 }; $x }
    is k(), 4, 'a store through OUTER:: in a loop';
    sub m() { my $x = 1; my $b = { { my $x = 3; $OUTER::OUTER::x } }; $x = 8; run-it $b }
    is m(), 8, 'two scopes out';
    sub r($n) { my $x = $n; my $b = { my $x = 0; $OUTER::x }; $n ?? (r($n - 1), $b()).flat.List !! ($b(),) }
    is r(3), (0, 1, 2, 3), 'each activation of a recursive routine has its own';
    sub p($x) { my $b = { my $x = 0; $OUTER::x }; run-it $b }
    is (p($_) for ^3), (0, 1, 2), 'a parameter';
}

{
    sub f(*@_) { my $n = 0; run-it { for @_ { $n += $_ } }; $n }
    is f(1, 2, 3), 6, '@_ in a block passed to a routine';
    sub g(*@_) { @_.push(4); run-it { @_.elems } }
    is g(1, 2), 3, '@_ after a push';
    sub h(*@_) { my @r; run-it { @r.push($_ * 2) for @_ }; @r }
    is (h($_, 1) for ^3), ((0, 2), (2, 2), (4, 2)), '@_ of each call';
    sub k(*@_) { my $l = Lock.new; $l.protect: { my $s = 0; for @_ { $s += $_ }; $s } }
    is k(5, 6), 11, '@_ in a protected block';
    class C { method m(*@_) { my $s = ''; run-it { $s ~= $_ for @_ }; $s } }
    is C.m('a', 'b'), 'ab', '@_ of a method';
}

{
    sub callee() { $CALLER::d }
    sub f() { my $d is dynamic = 1; $d = 7; callee() }
    is (f() for ^3), (7, 7, 7), 'a caller-scope read still finds the variable';
    sub g() { my $x = 1; $x = 3; EVAL '$x + 1' }
    is (g() for ^3), (4, 4, 4), 'so does EVAL';
    sub h() { my $x = 1; $x = 4; my $b = { OUTER::<$x> }; $b() }
    is h(), 4, 'and OUTER::<$x>';
}

# Hot routines that compare containers, run often enough to be compiled.
{
    sub same(\a, \b) { my $x := a; my $y := b; $x =:= $y }
    my $o = class Obj {}.new;
    my $hits = 0;
    for ^600 { my $p = $o; $hits++ if $_ %% 2 ?? same($o, $o) !! same($p, $o) }
    is $hits, 300, '=:= in a routine called often';
    sub vars() { my $a = 1; my $b := $a; my $c = 1; ($a =:= $b, $a =:= $c, $b =:= $a).join(',') }
    is (vars() for ^400).unique, 'True,False,True', 'variables that share a container';
    sub elems(@a) { my $x := @a[0]; (@a[0] =:= $x, @a[1] =:= $x).join(',') }
    is (elems([1, 1]) for ^400).unique, 'True,False', 'elements';
    sub rebind($n) { my $a = 1; my $b = 1; $b := $a if $n %% 2; $a =:= $b }
    is (rebind($_) for ^400).Bag, (True => 200, False => 200).Bag, 'a rebind that depends on the call';
    sub order($n, $m) { my $c := $n cmp $m; $c =:= Less ?? 'l' !! $c =:= More ?? 'm' !! 's' }
    is (order($_ % 3, 1) for ^600).sort.squish, <l m s>, 'enum values';
    sub types($v) { $v.WHAT =:= Int }
    is (types($_ %% 2 ?? 1 !! 'a') for ^400).Bag, (True => 200, False => 200).Bag, 'type objects';
    sub first-from(@a, $w) { my $i = 0; while $i < @a { my $e := @a[$i]; return $i if $e =:= @a[$w]; $i++ }; -1 }
    is (first-from([4, 5, 6, 7], $_ % 4) for ^400).sort.squish, (0, 1, 2, 3), 'inside a loop with a return';
    sub loopy() { my $a = 1; my $n = 0; for ^50 { my $b := $_ %% 5 ?? $a !! $_; $n++ if $b =:= $a }; $n }
    is (loopy() for ^20).unique, 10, 'in a loop body';
    sub thrower($n) { my $a = $n; die 'x' unless $a =:= $a; $a }
    is (thrower($_) for ^400).sum, 79800, 'a guard';
}
