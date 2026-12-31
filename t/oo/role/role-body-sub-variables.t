use v6;
use Test;

# The `my` variables of a role's body belong to its subs in every class that
# does the role, however often the methods run and whatever the calling method
# declares itself.

plan 14;

# The number of calls of `&a` that do not answer `&want` of the call's number.
sub wrong(&a, &want) {
    my $bad = 0;
    for 1..600 { $bad++ if a() !eqv want($_) }
    $bad
}

role Counter {
    my $c = 0;
    my @seen;
    sub add($n) { $c += $n; $c }
    sub bump($n) { ++$c; $n ?? bump($n - 1) !! $c }
    sub note-one($n) { @seen.push($n); @seen.elems }
    method add { add(1) }
    method seen { note-one(1) }
    method count { $c }
}
class CA does Counter { }
class CB does Counter { }
is wrong({ CA.add }, { $_ }), 0, 'a sub writes and reads the variable of its role body';
is wrong({ CB.add }, { $_ }), 0, 'the other class has its own';
is wrong({ CA.seen }, { $_ }), 0, 'an array of the body';
is CA.count, 600, 'a method reads the same variable';

role Recursive {
    my $c = 0;
    sub bump($n) { ++$c; $n ?? bump($n - 1) !! $c }
    method bump { bump(1) }
}
class RA does Recursive { }
is wrong({ RA.bump }, { 2 * $_ }), 0, 'a recursive sub';

{
    my role Local {
        my $c = 0;
        sub bump($n) { ++$c; $n ?? bump($n - 1) !! $c }
        method bump { bump(1) }
    }
    my class LA does Local { }
    my class LB does Local { }
    is wrong({ LA.bump }, { 2 * $_ }), 0, 'a role declared in a block';
    is wrong({ LB.bump }, { 2 * $_ }), 0, 'and its other class';
}

role Shadowed {
    my $c = 7;
    sub add($n) { $c += $n; $c }
    sub outer($n) { my $c = 5; sub inner($m) { $c + $m }; inner($n) }
    sub param($c) { $c }
    method add { my $c = 100; EVAL '1'; add(1) + 0 * $c }
    method outer { outer(1) }
    method param { param(3) }
    sub only-reads($n) { $c }
    method only-reads { my $c = 5; only-reads(1) }
}
class SA does Shadowed { }
class SB does Shadowed { my $c = 1000; method own { $c } }
is SA.add, 8, 'a same-named variable of the calling method is not the body\'s';
is wrong({ SA.outer }, { 6 }), 0, 'a nested sub reads its own sub\'s variable';
is wrong({ SA.param }, { 3 }), 0, 'a parameter is nearer than the body\'s variable';
is SB.own, 1000, 'the class\'s own variable stays apart';
my $mixed = 3 but Shadowed;
is wrong({ $mixed.outer }, { 6 }), 0, 'a role mixed into a value';

role OnlyReads {
    my $c = 7;
    sub read($n) { $c }
    method m { my $c = 5; read(1) }
}
class OA does OnlyReads { }
is wrong({ OA.m }, { 7 }), 0, 'a sub that only answers the variable';
is wrong({ $mixed.only-reads }, { 7 }), 0, 'and one of a role mixed into a value';
