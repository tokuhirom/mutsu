use Test;

plan 42;

# The value of a `.map` block that answers a container: the topic, an element,
# an attribute. The result holds the containers, not copies.

{
    my @v = 1, 2, 3;
    $_ = $_ * 10 for @v.map({ $_ });
    is-deeply @v, [10, 20, 30], 'the topic';
    $_ = $_ * 10 for @v.map({ $_ if $_ > 10 });
    is-deeply @v, [10, 200, 300], 'the topic of a branch';
    my $n = 0;
    $_ = $_ * 10 for @v.map({ $n++; $_ });
    is-deeply @v, [100, 2000, 3000], 'the topic after a statement';
    is $n, 3, 'the statement ran';
    is-deeply @v.map({ $_ > 500 ?? $_ !! 7 }).List, (7, 2000, 3000), 'one branch answers a value';
}
{
    my @r = [1, 2], [3, 4];
    $_ = $_ * 10 for @r.map({ $_[0] });
    is-deeply @r, [[10, 2], [30, 4]], 'an element';
    my @h = { a => 1 }, { a => 2, b => 3 };
    $_ = $_ * 10 for @h.map({ $_<a> });
    is-deeply @h, [{ a => 10 }, { a => 20, b => 3 }], 'a value of a hash';
    my class Q { has $.v is rw = 3 }
    my @q = Q.new, Q.new(v => 4);
    $_ = $_ * 10 for @q.map({ .v });
    is-deeply @q.map(*.v).List, (30, 40), 'an attribute';
    $_ = $_ * 10 for @q.map({ $_.v }).eager;
    is-deeply @q.map(*.v).List, (300, 400), 'an attribute, all at once';
}
{
    my @v = 1, 2, 3;
    my $e = @v.map({ $_ }).eager;
    $_++ for $e.list;
    is-deeply @v, [2, 3, 4], '.eager keeps the containers';
    my $l = @v.map({ $_ }).List;
    @v[0] = 9;
    is $l[0], 9, '.List too';
    my @copy = @v.map({ $_ });
    @copy[1] = 0;
    is-deeply @v, [9, 3, 4], 'an Array has containers of its own';
}
{
    dies-ok { $_ = $_ * 10 for (1, 2, 3).map({ $_ }) }, 'the items of a List are values';
    dies-ok { $_ = $_ * 10 for (1..3).map({ $_ }) }, 'those of a Range too';
    is-deeply (1, 2, 3).map({ $_ }).eager.List, (1, 2, 3), 'read all at once';
    my $x = 5;
    $_ = $_ * 10 for ($x, 6).map({ $_ }).head(1);
    is $x, 50, 'a variable in a List is its container';
}
# Values that are no plain scalar.
{
    my @l = [1, 2], [3, 4];
    is @l.map({ $_ }).eager.elems, 2, 'rows stay whole';
    is-deeply @l.map({ $_ }).eager.List, ([1, 2], [3, 4]), 'with their contents';
    is ((1, 2), (3, 4)).map({ $_ }).eager.elems, 2, 'lists of a List stay whole';
    is-deeply (1, Empty, 2).map({ $_ }).eager.List, (1, 2), 'an Empty is gone';
    is-deeply (slip(1, 2), 3).map({ $_ }).eager.List, (1, 2, 3), 'a Slip is spread';
    my @s = 1, 2;
    is-deeply @s.map({ slip($_, $_) }).eager.List, (1, 1, 2, 2), 'a block that answers a Slip';
    is-deeply [Int, Str].map({ $_ }).eager.List, (Int, Str), 'type objects';
    is-deeply (Nil, 1).map({ $_ }).eager.List, (Nil, 1), 'Nil';
    is-deeply (a => 1, b => 2).map({ $_ }).eager.List, (a => 1, b => 2), 'Pairs';
    is ('a' .. 'c').map({ $_ }).eager.join, 'abc', 'strings';
    my @o = (1|2), 3;
    is @o.map({ $_ }).eager.elems, 2, 'a Junction is one item';
    is [{ a => 1 }, { b => 2 }].map({ $_ }).eager.elems, 2, 'hashes stay whole';
    is [[1, 2], [3, 4]].map({ .[1] }).eager.join(','), '2,4', 'elements, all at once';
    is [[[1, 2],], [[3, 4],]].map({ .[0] }).eager.elems, 2, 'an element that is an Array';
}
{
    my Int @t = 1, 2;
    dies-ok { $_ = 'x' for @t.map({ $_ }) }, 'the type of an element is checked';
    is-deeply @t.List, (1, 2), 'and the element kept';
    my @f = 1, 2;
    is @f.grep({ |($_ - 1,) }).elems, 2, 'a grep asks for the truth of the Slip';
    is-deeply @f.map({ |($_,) }).List, (1, 2), 'the same, written out';
    is-deeply @f.map({ |($_, 0) }).List, (1, 0, 2, 0), 'a longer one';
}
{
    my @v = 1, 2, 3, 4;
    is-deeply @v.map({ next if $_ == 2; $_ }).eager.List, (1, 3, 4), 'with next';
    is-deeply @v.map({ last if $_ == 3; $_ }).eager.List, (1, 2), 'with last';
    is-deeply @v.map({ $_ }).grep(* > 2).map({ $_ }).eager.List, (3, 4), 'several stages';
    is-deeply @v.map({ $_++; $_ }).eager.List, (2, 3, 4, 5), 'written and answered';
    is-deeply @v, [2, 3, 4, 5], 'in the array';
    given 7 {
        is-deeply @v.map({ with $_ { $_ } }).eager.List, (2, 3, 4, 5), 'inside with';
        is $_, 7, 'the topic around is left alone';
    }
}
