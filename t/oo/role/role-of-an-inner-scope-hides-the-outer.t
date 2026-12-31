use Test;

# `my role R` in a branch, a loop or a routine is a role of its own: it does
# not replace the `R` around it.

plan 25;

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
# Above the declaration in a loop, every iteration means the outer role.
for 1, 2 -> $pass {
    is (5 but R).m, 1, "the outer role above one with parameters, pass $pass";
    my role R[::T] { method m { 8 } }
}
sub h {
    my role R { method m { 9 } }
    for 1..2 { my role R[::T] { method m { 8 } } }
    (5 but R).m
}
is h(), 9, 'a loop in a routine with a role of its own';
is h(), 9, '... called again';

is (5 but R).m, 1, 'the outer role at the end';
