use Test;

# ADR-19760 S2: every `@` store of a lazy list makes an Array whose tail is
# the list, keeping the array's identity, default and laziness. A binding
# keeps the list it is given, and a list that is not lazy is stored eagerly.
plan 18;

{
    my @a = |(1..*);
    ok @a.is-lazy, 'a slip of an infinite range keeps the array lazy';
    is @a[2], 3, 'and indexes it';
    is @a.WHAT, Array, 'it is an Array';
}

{
    our @A = 1..*;
    is @A[3], 4, 'an our array of an infinite range';
    ok @A.is-lazy, 'is lazy';
}

{
    my @d is default(42) = |(1..*);
    is @d.default, 42, 'the default stays on the lazy array';
}

{
    my class C { has @.x = 1..*; }
    is C.new.x[4], 5, 'an attribute initialized from an infinite range';
    ok C.new.x.is-lazy, 'is lazy';
}

{
    my @s = (1, 2, 4 ... *);
    is @s[5], 32, 'a geometric sequence';
    ok @s.is-lazy, 'is lazy';
}

{
    my @outer;
    my $store = { @outer = (1, 2, 3).map(* * 2) };
    $store();
    nok @outer.is-lazy, 'a store from a closure of a list that is not lazy is eager';
    is-deeply @outer, [2, 4, 6], 'and holds its elements';
}

{
    my class W { submethod c(Str:D $v) { "[$v]" } }
    my class X is W { }
    my @rv;
    lives-ok { @rv = X.new.WALK("c").quiet.invoke(42) }, 'a quiet WALK assigned in a closure';
    nok @rv.is-lazy, 'is stored eagerly';
    isa-ok @rv[0], Failure, 'and holds the failure it caught';
}

{
    my @a = <a b>;
    my @idx := (lazy 1,).cache;
    is-deeply @a[@idx], ('b',), 'a bound lazy index list indexes';
    is-deeply @a[@idx], ('b',), 'twice';
}

{
    state @st = 1..*;
    is @st[1], 2, 'a state array of an infinite range';
}
