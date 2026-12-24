use v6;
use Test;

# A weight of zero or less removes the element from a BagHash; a MixHash keeps
# a negative weight.

plan 14;

{
    my $b = <a a b>.BagHash;
    $b<a> = -3;
    is $b.raku, '("b"=>1).BagHash', 'a negative weight assigned to an element removes it';
    $b<b> -= 5;
    is $b.elems, 0, 'so does -= below zero';
    $b<new> = -1;
    is $b.elems, 0, 'a new key with a negative weight is not added';
}

{
    my $b = BagHash.new;
    $b<x>--;
    is $b.elems, 0, '-- of an absent element adds nothing';
    $b<x y> = 1, -1;
    is $b.raku, '("x"=>1).BagHash', 'a slice stores the positive weights only';
    $b<x y> = -2, 4;
    is $b.raku, '("y"=>4).BagHash', 'and removes the others';
}

{
    my %b is BagHash = <a a b>;
    %b<a> = -1;
    is %b.elems, 1, 'a hash variable that is a BagHash';
    is %b.total, 1, 'its total';
}

{
    my $b = <a b>.BagHash;
    $_ = -1 for $b.values;
    is $b.elems, 0, 'through .values';
    my $c = <a b>.BagHash;
    $_ = -1 for $c<a>;
    is $c.keys.sort.join(','), 'b', 'through a loop over an element';
}

{
    my class Counted { has $.seen = BagHash.new }
    my $c = Counted.new;
    $c.seen<a> = 2;
    $c.seen<a> = -2;
    is $c.seen.elems, 0, 'an element of an attribute';
}

{
    my $m = <a a b>.MixHash;
    $m<a> = -3;
    is $m<a>, -3, 'a MixHash keeps a negative weight';
    $m<b> = 0;
    is $m.elems, 1, 'and drops a zero one';
}

{
    my $b = <a a>.BagHash;
    is ($b<a> = -4), -4, 'the assignment answers the value it was given';
}
