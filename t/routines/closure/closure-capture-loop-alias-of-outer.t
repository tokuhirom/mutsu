use Test;

# A closure created in a loop body or a branch that captures a `:=` alias
# (or a sigilless `my \w = $k`) of a variable declared outside keeps that
# variable's container: a later write to it is seen (#22400). An alias of a
# per-iteration variable still keeps the iteration's value.

plan 8;

sub f { my int $k = 0; my @c; while $k < 2 { my \w = $k; @c.push(-> { w }); $k = $k + 1 }; @c.map({ $_() }).List }
is-deeply f(), (2, 2), 'sigilless alias of a native counter in a while body';

{
    my $k = 0; my @c;
    while $k < 2 { my \w = $k; @c.push(-> { w }); $k = $k + 1 }
    is-deeply @c.map({ $_() }).List, (2, 2), 'sigilless alias in a while body';
}
{
    my $k = 0; my @c;
    while $k < 2 { my $w := $k; @c.push(-> { $w }); $k = $k + 1 }
    is-deeply @c.map({ $_() }).List, (2, 2), ':= alias in a while body';
}
{
    my $r = 0; my &f;
    if True { my $y := $r; &f = -> { $y } }
    $r = 9;
    is f(), 9, ':= alias in an if branch sees a write after the branch';
}
{
    my $n = 0; my @g;
    for ^2 { my \t = $n; @g.push({ t }); $n++ }
    is-deeply @g.map({ $_() }).List, (2, 2), 'sigilless alias in a for body';
}
{
    my @c;
    for ^3 { my $x := $_; @c.push(-> { $x }) }
    is-deeply @c.map({ $_() }).List, (0, 1, 2), 'alias of the loop topic keeps each iteration';
}
{
    my @e; my $i = 0;
    while $i < 3 { my $v = $i; my $w := $v; @e.push(-> { $w }); $i++ }
    is-deeply @e.map({ $_() }).List, (0, 1, 2), 'alias of a body-local keeps each iteration';
}
{
    my @c;
    for ^3 { my $x = $_; @c.push(-> { $x }) }
    is-deeply @c.map({ $_() }).List, (0, 1, 2), 'a body-local copy keeps each iteration';
}
