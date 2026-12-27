use Test;

# https://github.com/tokuhirom/mutsu/issues/24877
# `handles <AT-POS>` / `handles <AT-KEY>` answer the container of the
# delegate's element, as the delegate's own accessor does.

plan 23;

class Row  { has @.a handles <AT-POS> }
class Item { has $.a handles <AT-POS> }
class Dict { has %.a handles <AT-KEY> }
role  Rows { has @.a handles <AT-POS> }
class Composed does Rows { }

{
    my $p = Row.new(a => [1, 2, 3]);
    my $x := $p[0];
    $x = 5;
    is-deeply $p.a, [5, 2, 3], 'a bound element writes the array';
    my $y := $p.AT-POS(2);
    $y = 7;
    is-deeply $p.a, [5, 2, 7], '... and so does a bound .AT-POS';
    $p[1]++;
    is-deeply $p.a, [5, 3, 7], '++';
    $_++ for $p[0], $p[1];
    is-deeply $p.a, [6, 4, 7], 'a loop over elements';
    sub set-it($v is rw) { $v = 0 }
    set-it($p[1]);
    is-deeply $p.a, [6, 0, 7], 'an is rw argument';
    my $copy = $p[0];
    $copy = 1;
    my @list = $p[0], 2;
    @list[0] = 1;
    is-deeply $p.a, [6, 0, 7], 'an assignment copies the element';
}

{
    my $p = Row.new(a => [1, 2]);
    nok $p[4].defined, 'an element that does not exist';
    is $p.a.elems, 2, '... is not created by reading it';
    my $x := $p[3];
    $x = 9;
    is $p.a[3], 9, '... and is by writing to its container';
}

{
    my $p = Item.new(a => [1, 2]);
    $p[1]++;
    is-deeply $p.a, [1, 3], 'an array in a scalar attribute';
    my $list = Item.new(a => (1, 2));
    dies-ok { $list[0]++ }, 'the elements of a List are values';
    is-deeply $list.a, (1, 2), '... and stay';
}

{
    my $p = Dict.new(a => { k => 1 });
    my $x := $p<k>;
    $x = 5;
    is-deeply $p.a, { k => 5 }, 'a bound hash entry';
    $p<k>++;
    $p<z>++;
    is-deeply $p.a, { k => 6, z => 1 }, '++ on hash entries';
    $p<y>[1] = 3;
    is $p.a<y>[1], 3, 'a nested store';
}

{
    my $p = Composed.new(a => [1, 2]);
    $p[1]++;
    is-deeply $p.a, [1, 3], 'an attribute that a role brings';
}

{
    my $inner = Row.new(a => [1, 2]);
    my $outer = Item.new(a => $inner);
    my $x := $outer[1];
    $x = 8;
    is-deeply $inner.a, [1, 8], 'a delegate that delegates';
}

{
    class Counts { has BagHash $.a handles <AT-KEY> }
    my $p = Counts.new(a => <a b a>.BagHash);
    is $p<a>, 2, 'a BagHash weight';
    $p<a>++;
    is $p.a<a>, 3, '... is written through the delegation';
}

{
    class Bytes { has $.a handles <AT-POS> }
    my $p = Bytes.new(a => Buf.new(1, 2));
    is $p[1] + 1, 3, 'an element of a Buf';
}

{
    class Node { has $.a is rw; has @.l }
    class Nodes {
        has @!nodes handles <AT-POS>;
        submethod BUILD { @!nodes[$_] = Node.new for ^3 }
    }
    my $nodes = Nodes.new;
    $nodes[$_].a = 10 + $_ for ^3;
    is-deeply (^3).map({ $nodes[$_].a }).List, (10, 11, 12),
        'assigning an attribute of each element leaves the elements in place';
    class Raw { has @!nodes = Node.new, Node.new; method AT-POS($i) is raw { @!nodes[$i] } }
    my $raw = Raw.new;
    $raw[$_].a = 10 + $_ for ^2;
    is-deeply (^2).map({ $raw[$_].a }).List, (10, 11), '... with an AT-POS that is raw';
    $raw[$_].l = $_, 7 for ^2;
    is-deeply (^2).map({ $raw[$_].l.List }).List, ((0, 7), (1, 7)), '... and an array attribute';
}
