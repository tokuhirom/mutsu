use v6;
use Test;

# A `my class` or `my role` is declared at compile time: its scope knows it
# before the declaration's place runs, and when that place never runs (#25215).

plan 14;

{
    my $r = (0 && my role R { method m { 5 } });
    is R.m, 5, 'a role in the right side of an && that does not run';
}
{
    my $r = (1 || my class C { method m { 6 } });
    is C.m, 6, 'a class in the right side of an ||';
}
{
    my $r = (Nil andthen my class C { method m { 7 } });
    is C.m, 7, 'a class behind andthen';
}
{
    my $r = 1 ?? 2 !! my class C { method m { 8 } };
    is C.m, 8, 'a class in a branch that is not taken';
    is $r, 2, 'the taken branch is the value';
}
{
    my $v = 7;
    my $i = 0;
    $i++ until [(my role R { method m { $v } }), $i > 2][1];
    is R.m, 7, 'a role in the condition of a loop';
}

sub plain($w) { my $x = g(); my class C { method m { 4 } }; sub g { C.new.m }; $x + $w }
is plain(8), 12, 'a sub uses a class ahead of its declaration';
is plain(9), 13, 'and on the next call';

sub composed { my $x = g(); my role R { method m { 4 } }; my class C does R { }; sub g { C.new.m }; $x }
is composed, 4, 'a class that does a role declared behind the call';

sub derived { my $x = g(); my class P { method m { 4 } }; my class C is P { }; sub g { C.new.m }; $x }
is derived, 4, 'a class that is a class declared behind the call';

if 1 {
    my $x = g();
    my role R { method m { 4 } };
    my class C does R { };
    sub g { C.new.m }
    is $x, 4, 'in the body of an if';
}

my @seen;
for 1, 2 -> $w {
    my $x = g();
    my class C { method m { 10 } };
    sub g { C.new.m }
    @seen.push: $x + $w;
}
is @seen, (11, 12), 'in the body of a for';

{
    my $x = h();
    my class C { has $.a = 3; };
    sub h { C.new.a }
    is $x, 3, 'the initializer of an attribute';
}

class Point { method m { 'outer' } }
{
    my $before = Point.new.m;
    my class Point { method m { 'inner' } }
    sub g { Point.new.m }
    is ($before, g()), <outer inner>, 'code ahead of the declaration means the type further out';
}
