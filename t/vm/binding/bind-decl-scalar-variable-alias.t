use v6;
use Test;

# `my $x := $y` between two plain scalars of one frame binds both names to
# one container, which the env-free bind lane (#17874) seats directly in both
# slots. Every observable of the general bind must hold.

plan 17;

{
    my $y = 1;
    my $t := $y;
    $t = 5;
    is $y, 5, 'a write through the alias reaches the source';
    $y = 7;
    is $t, 7, 'a write to the source is seen through the alias';
}

{
    my $x = 1;
    my $c := $x;
    my $d := $c;
    $d = 9;
    is $x, 9, 'a chained alias joins the same container';
    is $c, 9, 'the middle alias sees it too';
}

{
    my @seen;
    my $y = 0;
    for ^3 {
        my $t := $y;
        $t++;
        @seen.push: $t;
    }
    is-deeply @seen, [1, 2, 3], 'a bind in a loop body re-binds each iteration';
    is $y, 3, 'every iteration wrote the same source';
}

{
    my $y;
    my $t := $y;
    $t = 'set';
    is $y, 'set', 'an unassigned source (its type object) is bound, not frozen';
}

{
    my $y is default(42) = 1;
    my $t := $y;
    $t = Nil;
    is $y, 42, "Nil through the alias resets to the source's default";
}

{
    my $y = 1;
    my $t := $y;
    is $t.VAR.WHAT, Scalar, 'the alias is a Scalar container';
}

{
    my $y = 1;
    my $t := $y;
    my $u = 2;
    $t := $u;
    $t = 3;
    is $u, 3, 'a later rebind of the alias moves it to the new source';
    is $y, 1, 'and leaves the first source alone';
}

{
    my $y = 1;
    my $t := $y;
    my &f = { $t = 10 };
    f();
    is $y, 10, 'a closure writing the alias reaches the source';
}

sub g($p) { my $t := $p; $t = 2 }
dies-ok { g(1) }, 'an alias of a readonly parameter stays readonly';

# A hot loop, so the compiled body runs the whole statement as one step.
{
    my $y = 0;
    my $last;
    for ^2000 {
        my $t := $y;
        $t++;
        $last := $t;
    }
    is $y, 2000, 'every hot iteration wrote through a fresh alias';
    $last = -1;
    is $y, -1, 'the last alias still shares the source container';
}

{
    my $y = 1;
    my @cells;
    for ^1000 {
        my $t := $y;
        @cells.push: $t.VAR;
    }
    ok @cells.map(*.WHICH).unique == 1, 'each iteration aliases the same Scalar';
    is $y.VAR.name, '$y', ".VAR.name of the source is its own name";
}
