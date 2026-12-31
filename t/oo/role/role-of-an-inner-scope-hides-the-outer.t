use Test;

# `my role R` in a branch, a loop or a routine is a role of its own: it does
# not replace the `R` around it.

plan 28;

my role R { method m { 1 } }

if True { my role R { method m { 2 } }; is (5 but R).m, 2, 'the role of an if' }
is (5 but R).m, 1, 'the outer role after an if';

if False { } else { my role R { method m { 2 } }; is (5 but R).m, 2, 'the role of an else' }
is (5 but R).m, 1, 'the outer role after an else';

for 1, 2 { my role R { method m { 2 } }; is (5 but R).m, 2, 'the role of a for' }
is R.new.m, 1, 'the outer role after a for';

sub f { my role R { method m { 3 } }; (5 but R).m }
is f(), 3, 'the role of a routine';
is (5 but R).m, 1, 'the outer role after the call';
is f(), 3, 'the role of the routine again';

my $c = { my role R { method m { 4 } }; 5 but R };
my $o = $c();
is $o.m, 4, 'the role of a closure';
nok $o ~~ R, 'it is not the outer role';
is (5 but R).m, 1, 'the outer role after the closure';

given 5 { my role R { method m { 5 } }; is (5 but R).m, 5, 'the role of a given' }
my class C does R { }
is C.new.m, 1, 'a class composes the outer role';

# Several of the name in one scope are still candidates of one role.
if True {
    my role R[$x] { method m { $x } }
    my role R[$x, $y] { method m { $x + $y } }
    is (5 but R[3]).m, 3, 'the first candidate in a branch';
    is (5 but R[3, 4]).m, 7, 'the second candidate in a branch';
}
sub g {
    my role R[$x] { method m { $x } }
    my role R[$x, $y] { method m { $x + $y } }
    (5 but R[3]).m, (5 but R[3, 4]).m
}
is g(), (3, 7), 'candidates in a routine';
is g(), (3, 7), 'candidates in a routine, called again';

if True {
    my role R { ... }
    my role R { method m { 6 } }
    is (5 but R).m, 6, 'a stub and its definition';
}
is (5 but R).m, 1, 'the outer role at the end';

# Above its declaration in a loop body, the name means the outer role on every
# iteration.
{
    my role L { method m { 'outer' } }
    my @seen;
    for 1..3 { @seen.push: (try (5 but L).m) // 'none'; my role L[::T] { method m { 'inner' } } }
    is @seen.join(' '), 'outer outer outer', 'for';
    @seen = ();
    my $i = 0;
    while $i++ < 3 { @seen.push: (5 but L).m; my role L { method m { 'inner' } }; @seen.push: (5 but L).m }
    is @seen.join(' '), 'outer inner outer inner outer inner', 'while';
    @seen = do for 1..3 { my $r = (5 but L).m; my role L { method m { 'inner' } }; $r }
    is @seen.join(' '), 'outer outer outer', 'do for';
    @seen = ();
    loop (my $j = 0; $j < 2; $j++) { @seen.push: (5 but L).m; my role L { method m { 'inner' } } }
    is @seen.join(' '), 'outer outer', 'loop';
}
{
    my class K { method m { 'outer' } }
    my @seen;
    for 1..2 { @seen.push: K.m; my class K { method m { 'inner' } }; @seen.push: K.m }
    is @seen.join(' '), 'outer inner outer inner', 'a class';
}
{
    my role P[Int $p] { method m { 'outer' } }
    sub w { my role P { method m { 'a' } }; for 1..2 { my role P[::T] { method m { 'b' } } }; (5 but P).m }
    is w() ~ w(), 'aa', 'a loop in a sub that declares one';
    is (5 but P[7]).m, 'outer', 'and the outer one after it';
}
