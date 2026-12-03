use Test;

# ADR-19760 S2: an Array built from a lazy list as a value -- the `[...]`
# literal, `.Array`, a lazy slurpy, an unbounded range coerced to an Array --
# is an Array whose lazy tail is the list: lazy, indexable, and an Array by
# identity (`.WHICH` is `Array|...`, not a Seq's).
plan 21;

{
    my $a = [1..*];
    is $a.WHAT, Array, '[1..*] is an Array';
    ok $a.is-lazy, 'and is lazy';
    is $a[3], 4, 'and indexes';
    ok $a.WHICH.Str.starts-with('Array|'), 'and has an Array identity';
}

{
    my $b = [1, 2 ... *];
    ok $b.WHICH.Str.starts-with('Array|'), '[infinite sequence] has an Array identity';
    is $b[4], 5, 'and indexes';
}

{
    my $c = (1..*).Array;
    ok $c.is-lazy, '.Array of an unbounded range is lazy';
    is $c[2], 3, 'and indexes';
    ok $c.WHICH.Str.starts-with('Array|'), 'and has an Array identity';
    $c[1] = 99;
    is-deeply $c[0..3], (1, 99, 3, 4), 'an element store lands in it';
}

{
    my $d = (1, 2 ... *).map(* * 2).Array;
    ok $d.is-lazy, '.Array of a lazy pipe is lazy';
    is $d[3], 8, 'and indexes';
}

{
    sub f(*@s) { @s.is-lazy, @s[2], @s.WHICH.Str.starts-with('Array|') }
    is-deeply f(1..*), (True, 3, True), 'a slurpy bound to an unbounded range';
    is-deeply f((1, 2 ... *)), (True, 3, True), 'a slurpy bound to an infinite sequence';
}

{
    my class C { has @.r = 1..*; }
    ok C.new.r.is-lazy, 'an attribute initialized from an unbounded range is lazy';
    is C.new.r[4], 5, 'and indexes';
}

{
    my ($x, @rest) = 1, 2, 3;
    is $x, 1, 'a destructuring assignment still binds its head';
    is-deeply @rest, [2, 3], 'and its rest';
}

{
    my $l = (1..*).List;
    ok $l.is-lazy, '.List of an unbounded range stays lazy';
    is $l.WHAT, List, 'and is a List';
}

{
    my @a = 1..*;
    is-deeply (@a[2],), (3,), 'an element read inside a list literal reifies the tail';
}
