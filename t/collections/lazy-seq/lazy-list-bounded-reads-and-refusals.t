use Test;

# RakuLaws S02-types/list, S02-types/whatever, S03-feeds/basic,
# S03-operators/{buf-edges,compare-edges,repeat} (#23527).

plan 54;

# An empty or bounded slice reads only what it names.
{
    my $l = 5 xx *;
    is-deeply $l[^0], (), 'an empty range of an endless list';
    is-deeply $l[()], (), 'an empty list of indices';
    is-deeply $l[0^..3], (5, 5, 5), 'a range without its start';
    is-deeply $l[0^..^3], (5, 5), 'a range without its ends';
    is-deeply $l[1.2..2.9], (5, 5), 'a range of fractions';

    my $taken = 0;
    my @a = lazy gather { loop { $taken++; take $taken } };
    is-deeply @a[^0], (), 'an empty slice of a lazy array';
    is $taken, 0, '... runs nothing';
    is-deeply @a[1..2], (2, 3), 'a slice';
    is $taken, 3, '... runs up to its end';
}

# A range subscript steps from its start, and each step is truncated.
{
    my @a = ^9;
    is-deeply @a[1.5..3], (1, 2), 'a fractional start';
    is-deeply @a[0.5..^3.5], (0, 1, 2), 'fractional ends, the last excluded';
    is-deeply @a[0.5^..3], (1, 2), 'a fractional start, excluded';
    is-deeply @a[^2.5], (0, 1, 2), 'a fractional end';
    is-deeply @a[2/2..3], (1, 2, 3), 'a whole Rat';
    is-deeply @a[3..2.5], (), 'an empty range';
}

# `xx` repeats the container that it is given.
{
    my @x = 1, 2;
    my $s = @x xx 2;
    ok $s[0] =:= @x, 'an array is repeated, not copied';
    @x.push(3);
    is-deeply $s[1].List, (1, 2, 3), '... so a later push shows';

    my %h = a => 1;
    my $r = %h xx 2;
    %h<b> = 2;
    is $r[0].elems, 2, 'and a hash';

    my @fresh = [1, 2] xx 2;
    @fresh[0].push(9);
    is-deeply @fresh, [[1, 2, 9], [1, 2]], 'a literal array is built each time';
    my @grid = [0 xx 2] xx 2;
    @grid[0][0] = 1;
    is-deeply @grid, [[1, 0], [0, 0]], '... nested too';
    my $t = (@x, 2) xx 2;
    nok $t[0] === $t[1], 'a list around a variable is built each time';

    my @none;
    is-deeply (|@none xx 3), ().Seq, 'an empty Slip repeated is empty';
}

# A whatever slice takes what it needs from an endless source.
{
    my @a = 1, 2, 3;
    @a[*] = 9 xx *;
    is-deeply @a, [9, 9, 9], '@a[*] = endless';
    my @b = 1, 2;
    is-deeply (@b[*] = 5, 6, 7), (5, 6), 'its value is what was stored';
    my @e;
    @e[*] = 9 xx *;
    is-deeply @e, [], 'an empty array stays empty';
}

{
    my $l = (1...*);
    ok $l eqv $l, 'a lazy list is eqv itself';
    throws-like { (1...*) eqv (1...*) }, X::Cannot::Lazy, action => 'eqv',
        message => 'Cannot eqv a lazy list', 'two lazy lists';
}

# The refusals name the operation and the type.
{
    my @a = 1..*;
    my $l = (1..*).list;
    sub refuses(&code, $message, $what) {
        subtest $message => {
            plan 2;
            my $r = try code();
            my $e = $! // $r.exception;
            is $e.message, $message, 'message';
            is $e.what, $what, 'what';
        }
    }
    my \lazy = 'a lazy list onto a';
    refuses { @a.rotate }, "Cannot .rotate {lazy} Array", 'Array';
    refuses { $l.rotate }, "Cannot rotate {lazy} List", 'List';
    refuses { (1...*).rotate }, "Cannot .rotate {lazy} Seq", 'Seq';
    refuses { @a.sort }, "Cannot .sort {lazy} Array", 'Array';
    refuses { sort @a }, "Cannot .sort {lazy} Array", 'Array';
    refuses { $l.sort }, "Cannot .sort {lazy} List", 'List';
    refuses { (1...*).sort }, "Cannot .sort {lazy} List", 'List';
    refuses { @a.Bag }, "Cannot coerce {lazy} Bag", 'Bag';
    refuses { (1...*).SetHash }, "Cannot coerce {lazy} SetHash", 'SetHash';
    refuses { set(@a) }, "Cannot coerce {lazy} Set", 'Set';
    refuses { bag(1..*) }, "Cannot coerce {lazy} Bag", 'Bag';
    refuses { mix(1...*) }, "Cannot coerce {lazy} Mix", 'Mix';
    refuses { @a (|) (1, 2) }, "Cannot union {lazy} set", 'set';
    refuses { @a (|) 1 }, "Cannot coerce {lazy} Set", 'Set';
    refuses { @a (&) (1, 2) }, "Cannot coerce {lazy} Set", 'Set';
    refuses { @a (-) (1, 2) }, "Cannot coerce {lazy} Set", 'Set';
    refuses { @a (^) (1, 2) }, "Cannot coerce {lazy} Set", 'Set';
    refuses { @a (.) (1, 2) }, "Cannot coerce {lazy} Bag", 'Bag';
    throws-like { 1 (elem) @a }, X::Cannot::Lazy,
        message => 'Cannot (elem) a lazy list', '(elem)';
    throws-like { (1..*) (cont) 1 }, X::Cannot::Lazy,
        message => 'Cannot (elem) a lazy list', '(cont)';

    my @p;
    refuses { @p.append(1..*) }, "Cannot push {lazy} Array", 'Array';
    refuses { append @p, (5 xx *) }, "Cannot push {lazy} Array", 'Array';
    refuses { @p.append(@a) }, "Cannot push {lazy} Array", 'Array';
    refuses { my @r <== (1..*) }, "Cannot push {lazy} Array", 'Array';
    refuses { (1..*) ==> my @q; }, "Cannot push {lazy} Array", 'Array';
    is @p.elems, 0, 'and nothing was appended';
    my $s = (1...*);
    @p.append($s);
    @p.append($l, 3);
    is @p.elems, 3, 'an endless list in a scalar is one element';
}
