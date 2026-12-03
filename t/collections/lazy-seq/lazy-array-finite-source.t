use Test;

# ADR-19760: an `@` array assigned a finite lazy source (`lazy gather`,
# `lazy 1..3`, a `.map` over one) keeps that source as its lazy tail, like an
# infinite one. The array is lazy until a read exhausts the source; it is
# eager from then on, and `.elems`/prefix `+` answer.
plan 27;

{
    my @a = lazy gather { take $_ for 1..3 };
    my $which = @a.WHICH;
    ok @a.is-lazy, 'a lazy gather leaves the array lazy';
    is @a[1], 2, 'an index reads it';
    ok @a.is-lazy, 'a partial read leaves it lazy';
    ok @a.WHICH eqv $which, 'the array keeps its identity';
    throws-like { @a.elems }, X::Cannot::Lazy, '.elems of a lazy array throws';
}

{
    my @f = lazy 1..3;
    my $seen = '';
    for @f { $seen ~= $_ }
    is $seen, '123', 'a for loop reads every element';
    nok @f.is-lazy, 'a loop to the end leaves the array eager';
    is +@f, 3, 'and prefix + answers';
    is @f.elems, 3, 'and .elems answers';
}

{
    my @f = lazy 1..3;
    for @f { last }
    ok @f.is-lazy, 'a loop left by last leaves it lazy';
}

{
    my @x = lazy 1..3;
    is @x[5], Any, 'an index past the end reads Any';
    nok @x.is-lazy, 'and leaves the array eager';
    is +@x, 3, 'prefix + then counts the elements';
    is @x.WHAT, Array, 'it is an Array';
}

{
    my @i = lazy 1..3;
    @i[5] = 1;
    is-deeply @i, [1, 2, 3, Any, Any, 1], 'a store past the end reifies the source';
}

{
    my @j = lazy 1..3;
    is @j.shift, 1, 'shift reads the first element';
    ok @j.is-lazy, 'and leaves the rest lazy';
}

{
    my @k = lazy 1..3;
    is-deeply @k.splice(1, 1), [2], 'a bounded splice removes from the source';
    ok @k.is-lazy, 'and leaves the rest lazy';
}

{
    my @h = lazy 1..3;
    is-deeply @h.eager, [1, 2, 3], '.eager reifies it';
    nok @h.is-lazy, 'and leaves it eager';
}

{
    my Int @t = lazy gather { take 10; take 'x' };
    ok @t.is-lazy, 'a typed array keeps a lazy source as its tail';
    is @t[0], 10, 'and reads its elements';
    throws-like { @t[1] }, X::TypeCheck::Assignment,
        'an element of the wrong type fails when the array reaches it';
    is @t.of, Int, 'the element type stays';
}

{
    my @abc = lazy <a b c>;
    is-deeply (@abc ... *).head(5).List, <a b c d e>,
        'a finite lazy array seeds a sequence with its elements';
    nok @abc.is-lazy, 'and is read whole';
}
