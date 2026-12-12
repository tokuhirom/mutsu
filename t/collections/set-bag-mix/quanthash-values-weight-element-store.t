use Test;

# A mutable QuantHash's `.values` weight cells, held in a List, write every
# store through to the QuantHash's weight, whichever assignment path reaches
# them (#20890).

plan 10;

{
    my $v = BagHash.new(<m m>);
    my @c := $v.values.List;
    @c[0] = 5;
    is-deeply $v, BagHash.new-from-pairs('m' => 5), 'element assignment sets the weight';
    is-deeply @c.List, (5,), 'the list element holds the new weight';
}

{
    my $v = BagHash.new(<m m n>);
    my @c := $v.values.List;
    my $i = $v.keys.first(:k, 'm');
    @c[$i] = 0;
    is $v.elems, 1, 'a zero weight assigned through an element removes the key';
    nok $v<m>, 'the removed key is gone';
}

{
    my $v = BagHash.new(<m m>);
    my $c := $v.values.List;
    $c[0] = 4;
    is $v<m>, 4, 'element assignment through a scalar-bound list';
}

{
    my $v = BagHash.new(<m m>);
    my @c := $v.values.List;
    @c[0]++;
    is $v<m>, 3, 'an element increment steps the weight';
    --@c[0];
    --@c[0];
    --@c[0];
    is $v.elems, 0, 'decrementing an element to zero removes the key';
}

{
    my $v = BagHash.new(<m m>);
    $v.values.map({ $_++ }).eager;
    is $v<m>, 3, 'an increment of the topic in .map steps the weight';
}

{
    my $v = MixHash.new(<m>);
    my @c := $v.values.List;
    @c[0] = 2.5;
    is $v<m>, 2.5, 'a MixHash weight cell takes the store';
}

{
    my $v = SetHash.new(<m>);
    my @c := $v.values.List;
    @c[0] = False;
    is $v.elems, 0, 'a SetHash weight cell set to False removes the key';
}
