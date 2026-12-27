# The list routines called as subs, over and over from one place: the call is
# remembered as one of a built-in, which must not change what it answers.
use Test;

plan 42;

my @a = 3, 1, 3, 2, 2, 1;

# Every answer of a call made five times in one place.
sub each-time(&code) { (^5).map({ code().gist }).unique.join('|') }

is each-time({ unique(@a) }), '(3 1 2)', 'unique';
is each-time({ squish(@a) }), '(3 1 3 2 1)', 'squish';
is each-time({ repeated(@a) }), '(3 2 1)', 'repeated';
is each-time({ unique(@a, :as(* % 2)) }), '(3 2)', 'unique :as';
is each-time({ unique(@a, :with({ $^a == $^b })) }), '(3 1 2)', 'unique :with';
is each-time({ unique(1, 1, 2) }), '(1 2)', 'unique of plain values';
is each-time({ unique(5) }), '(5)', 'unique of one value';
is each-time({ squish('a', 'a', 'b') }), '(a b)', 'squish of plain values';
is each-time({ map({ $_ + 1 }, @a) }), '(4 2 4 3 3 2)', 'map';
is each-time({ map({ $_ * 2 }, 1, 2, 3) }), '(2 4 6)', 'map of plain values';
is each-time({ map(-> $x, $y { $x + $y }, @a) }), '(4 5 3)', 'map of two at a time';
is each-time({ grep({ $_ > 1 }, @a) }), '(3 3 2 2)', 'grep';
is each-time({ grep(Int, 1, 'a', 2) }), '(1 2)', 'grep of a type';
is each-time({ grep({ $_ > 1 }, @a, :k) }), '(0 2 3 4)', 'grep :k';
is each-time({ first({ $_ < 3 }, @a) }), '1', 'first';
is each-time({ first({ $_ < 3 }, @a, :end) }), '1', 'first :end';
is each-time({ flat(@a, (4, (5, 6))) }), '(3 1 3 2 2 1 4 5 6)', 'flat';
is each-time({ reduce({ $^a - $^b }, @a) }), '-6', 'reduce';
is each-time({ produce(&[+], @a) }), '(3 4 7 9 11 12)', 'produce';
is each-time({ classify({ $_ %% 2 ?? 'even' !! 'odd' }, @a)<even> }), '[2 2]', 'classify';
is each-time({ categorize({ $_ > 1 ?? ('big', 'all') !! 'all' }, @a)<big> }), '[3 3 2 2]', 'categorize';

# What a block does to its topic reaches the array.
{
    my @w = 1, 2, 3;
    for ^3 { map({ $_++ }, @w).eager }
    is @w.join(','), '4,5,6', 'map writes to the elements';
}

# One place, called with lists of different kinds.
{
    my @got;
    for @a, (1, 1, 2), (4, 4, 5).Seq, 1..3, $(1, 1), { a => 1 }, 'x' -> \list {
        @got.push: unique(list).elems;
    }
    is @got.join(','), '3,2,2,3,1,1,1', 'unique of lists of many kinds';
}

# A Junction threads, a missing match is Nil, and an error passes through.
is each-time({ first({ $_ > 9 }, @a) }), 'Nil', 'first finds nothing';
dies-ok { for ^3 -> $i { map({ die 'no' if $i == 2; $_ }, @a).eager } }, 'a block that dies';

# `last` and `return` leave through the routine.
is (gather for ^4 -> $i { take $i; map({ last if $i == 2 }, 1).eager; }).elems, 4,
    'last ends the map only';
sub finds($want) { map({ return "found $_" if $_ == $want }, @a).eager; 'none' }
is (3, 9, 2).map({ finds($_) }).join(','), 'found 3,none,found 2', 'return out of map';

# The elements of an object with an identity of its own.
{
    my class Named { has $.n; method WHICH { ValueObjAt.new("Named|$.n") } }
    my @n = Named.new(n => 1), Named.new(n => 1), Named.new(n => 2);
    is (^3).map({ unique(@n).elems }).join(','), '2,2,2', 'unique asks WHICH';
}

# A routine of the name, declared in an inner scope or bound to a variable.
{
    sub call-it(&unique) { unique(@a) }
    is call-it({ 'mine' }), 'mine', 'a parameter named &unique';
    my sub map(|c) { 'my map' }
    is (^3).map({ map({ $_ }, @a) }).join(','), 'my map,my map,my map', 'a lexical sub map';
}

# What the distinct routines hand out are the elements, kept or not.
for (unique => { unique(@^l) }, squish => { squish(@^l) }, repeated => { repeated(@^l) }) -> (:key($name), :value(&code)) {
    my @l = 7, 7, 8, 8;
    my $kept;
    $kept = code(@l) for ^3;
    is $kept.join(','), '7,8', "$name kept in a variable";
    is @l.join(','), '7,7,8,8', "$name leaves the list alone";
}
{
    my @l = 7, 7, 8;
    my ($u, $s, $r);
    for ^3 { $u = @l.unique; $s = @l.squish; $r = @l.repeated }
    is $u.join(','), '7,8', '.unique kept in a variable';
    is $s.join(','), '7,8', '.squish kept in a variable';
    is $r.join(','), '7', '.repeated kept in a variable';
    my $w = @l.unique;
    $_++ for $w.list;
    is @l.join(','), '8,7,9', 'the items of a kept .unique are the elements';
}
{
    my @mixed = 1, '1', 1.0, 1e0, True, 1;
    my $k;
    $k = unique(@mixed) for ^3;
    is $k.elems, 5, 'values of different types are distinct';
    my @holes;
    @holes[2] = 5;
    $k = unique(@holes) for ^3;
    is $k.elems, 2, 'unassigned elements';
}
