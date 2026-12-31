use Test;

# The parameter of `while` and `until`: its type and `where` clause are
# checked, and its traits hold as those of a routine's parameter do.

plan 16;

throws-like { my $n = 3; while $n -> Str $x { flunk 'the body runs'; last } },
    X::TypeCheck::Binding::Parameter, 'while -> Str $x';
throws-like { my @a = 1, 2; while @a -> Int $x is copy { flunk 'the body runs'; last } },
    X::TypeCheck::Binding::Parameter, 'while -> Int $x is copy';
throws-like { my $n = 3; while $n -> $x where 1..2 { flunk 'the body runs'; last } },
    X::TypeCheck::Binding::Parameter, 'while -> $x where';
{
    my $n = 3;
    my @seen;
    while $n -> Int $x { @seen.push($x); $n-- }
    is-deeply @seen, [3, 2, 1], 'a value the type takes';
    is (do { my $m = 3; my @r = do while $m -> Int $x { $m--; $x }; @r }), [3, 2, 1],
        'the values of such a loop';
}
{
    sub f { my $n = 3; while $n -> Int $x { return $x if $x == 2; $n-- } }
    is f(), 2, 'return from such a loop';
    my $n = 3;
    my @seen;
    OUTER: while $n -> Int $x {
        $n--;
        while $n -> Int $y { next OUTER if $y == 1; @seen.push("$x $y"); $n-- }
    }
    is @seen, '3 2', 'next of an outer loop';
}

{
    my $a = 4;
    while $a -> $x is raw { $x++; last }
    is $a, 5, 'is raw writes the condition';
    my @a = 1, 2;
    while @a[0] -> Int $x is raw { $x = 7; last }
    is-deeply @a, [7, 2], 'an element too';
    my %h = k => 1;
    while %h<k> -> $x is raw { $x = 0 }
    is-deeply %h, %(k => 0), 'until it is false';
}
dies-ok { while 4 -> $x is raw { $x = 7; last } }, 'a value in no container is refused';

{
    my $n = 3;
    my @c;
    while $n -> $x is copy { @c.push({ $x++ }); $n-- }
    is-deeply @c.map({ $_() }).List, (3, 2, 1), 'closures over $x is copy';
    $n = 3;
    @c = ();
    while $n -> Int $x is copy { @c.push({ $x++ }); $n-- }
    is-deeply @c.map({ $_() }).List, (3, 2, 1), 'closures over Int $x is copy';
}
{
    my $n = 3;
    my $log = '';
    while $n -> $x where 1..3 { FIRST $log ~= 'f'; NEXT $log ~= $x; LAST $log ~= 'L'; $n-- }
    is $log, 'f321L', 'the phasers of a loop with a where clause';
    $n = 3;
    $log = '';
    while $n -> Int $_ is copy { FIRST $log ~= 'f'; NEXT $log ~= $_; LAST $log ~= 'L'; $n-- }
    is $log, 'f321L', 'the phasers of a loop with a $_';
}
{
    my @a = 4, 5;
    given @a -> $_ is copy { my @b = $_; is @b.elems, 1, 'a copied $_ is one item' }
}
