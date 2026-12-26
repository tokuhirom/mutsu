use v6;
use Test;

# The block of a `.map` writes the items its source hands out, whatever chain
# and signature lie between them.

plan 24;

{
    my @a = 1, 2, 3, 4;
    @a.map(-> $p is rw, $q { $p = 8 }).eager;
    is-deeply @a, [8, 2, 8, 4], 'one of two parameters is written';
    @a.map(-> $p, $q is rw { $q++ }).eager;
    is-deeply @a, [8, 3, 8, 5], 'and stepped';
    @a.map(<-> $p, $q { ($p, $q) = ($q, $p) }).eager;
    is-deeply @a, [3, 8, 5, 8], 'two parameters are swapped';
}
{
    my @b = [1, 2], [3, 4];
    @b.map(<-> $p, $q { $q = 9 }).eager;
    is-deeply @b, [[1, 2], 9], 'an element that holds an Array is replaced';
}
{
    my @a = 1, 2, 3;
    @a.unique.map({ $_ = 9 }).eager;
    is-deeply @a, [9, 9, 9], '.unique.map';
    @a.rotate.map({ $_++ }).eager;
    is-deeply @a, [10, 10, 10], '.rotate.map';
    map({ $_ = 1 }, @a.unique(:as({ rand }))).eager;
    is-deeply @a, [1, 1, 1], 'map(&block, list)';
    my @w = <a b>;
    @w.unique.map({ s/a/z/ }).eager;
    is-deeply @w, ['z', 'b'], 's///';
}
{
    my @a = 1;
    @a[0 .. 2].map(<-> $v { $v = 9 }).eager;
    is-deeply @a, [9, 9, 9], 'missing elements of a slice are made';
    my %h = a => 1;
    %h<a b>.map(-> $v is rw { $v++ }).eager;
    is-deeply %h, {a => 2, b => 1}, 'and those of a hash';
}
{
    my %h = a => 1;
    my %i = b => 2;
    is (|%h).map(-> $v { $v.key }).join, 'a', 'a slipped hash hands its Pairs to a parameter';
    my @x = |%h, 3;
    is @x.map(-> $v { $v.gist }).join(' '), 'a => 1 3', 'and so does an Array made of one';
    is (|%h, |%i).map(-> (:$key, :$value) { $key ~ $value }).join, 'a1b2', 'and a sub-signature';
    (|%h).map({ .value = 9 }).eager;
    is-deeply %h, {a => 9}, 'the Pairs share the containers of the values';
    (|%h, |%i).map({ .value++ }).eager;
    is-deeply (%h, %i), ({a => 10}, {b => 3}), 'of two hashes';
    my $g = {a => 1};
    %$g.map({ .value = 9 }).eager;
    is-deeply $g, ${a => 9}, '%$g';
    %($g).map({ .value++ }).eager;
    is-deeply $g, ${a => 10}, '%($g)';
}
{
    my class A { has $.a is rw = 1 }
    my @o = A.new, A.new;
    for @o.List».a -> $c is rw { $c = 4 }
    is @o».a.join(' '), '4 4', 'a hyper accessor of a List hands out the attributes';
    $_++ for @o.reverse».a;
    is @o».a.join(' '), '5 5', 'of a Seq too';
    @o.List».a.map({ $_ = 6 }).eager;
    is @o».a.join(' '), '6 6', 'in a .map';
    for @o.grep(*.a > 1)».a -> \v { v = 7 }
    is @o».a.join(' '), '7 7', 'to a sigilless parameter';
    $_ = 0 for @o».a;
    is @o».a.join(' '), '7 7', 'the Array made of an Array has containers of its own';
}
{
    my @a = 1, 2, 3;
    my @r = @a.unique.map({ $_ + 1 });
    is-deeply @r, [2, 3, 4], 'a block that writes nothing';
    is-deeply @a, [1, 2, 3], 'leaves the source as it was';
}
