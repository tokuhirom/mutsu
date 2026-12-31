use Test;

# Read above its declaration in a loop body, the name of a type means the
# outer type on every iteration, not only on the first.

plan 16;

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
    @seen = ();
    my $k = 0;
    repeat { @seen.push: (5 but L).m; my role L { method m { 'inner' } } } while $k++ < 1;
    is @seen.join(' '), 'outer outer', 'repeat';
}
{
    my role R[$p] { method m { "o$p" } }
    my @seen;
    for 1, 2 { @seen.push: (try (5 but R[7]).m) // '!'; my role R { method m { 'in' } } }
    is @seen.join(' '), 'o7 o7', 'a role with a parameter, then one without';
    @seen = ();
    my $i = 0;
    while $i++ < 2 { @seen.push: (try (5 but R[7]).m) // '!'; my role R[$q] { method m { "in$q" } } }
    is @seen.join(' '), 'o7 o7', 'two roles with parameters';
}
{
    my class K { method m { 'outer' } }
    my @seen;
    for 1..2 { @seen.push: K.m; my class K { method m { 'inner' } }; @seen.push: K.m }
    is @seen.join(' '), 'outer inner outer inner', 'a class';
}
{
    my enum E <a b>;
    my @seen;
    for 1..2 { @seen.push: E.enums.elems; my enum E <c d e> }
    is @seen.join(' '), '2 2', 'an enum';
}
{
    my subset S of Int;
    my @seen;
    for 1..2 { @seen.push: 5 ~~ S; my subset S of Str }
    is @seen.join(' '), 'True True', 'a subset';
}
{
    my role P[Int $p] { method m { 'outer' } }
    sub w { my role P { method m { 'a' } }; for 1..2 { my role P[::T] { method m { 'b' } } }; (5 but P).m }
    is w() ~ w(), 'aa', 'a loop in a sub that declares one';
    is (5 but P[7]).m, 'outer', 'and the outer one after it';
}

# The body still writes to what is around it.
{
    my $c = 0;
    my @q = gather for 1..3 { $c++; my enum E <a b c>; take $c; last if $c == 2 };
    is @q, [1, 2], 'a gather with last';
    is $c, 2, 'the variable of a key';
    $_ = 0;
    my $i = 0;
    while $i++ < 2 { $_++; my class K { }; for 1 { } }
    is $_, 2, 'the topic of a while';
    my @subs;
    for 1..2 { my class K { }; my $v = 0; @subs.push({ ++$v }) }
    @subs[0]() for ^3;
    is @subs[1](), 1, 'each iteration has its own variables';
}
