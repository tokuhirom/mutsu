use Test;

# `%h = @l.map({ $_[0] => $_ })` runs a body of its own, which reads the topic
# from a slot and gives the Pair the plain value (#23857). Nothing of that may
# show in the hash, the source or a later use of the same block.

plan 17;

{
    my @a = [1, 2], [3, 4];
    my %h = @a.map({ $_[0] => $_ });
    is-deeply %h, %(1 => [1, 2], 3 => [3, 4]), 'the topic under its first element';
    %h<1>[1] = 9;
    is @a[0][1], 9, 'the Array itself is shared';
    %h<1> = 5;
    is-deeply @a, [[1, 9], [3, 4]], 'the element of the source is not';
}

{
    my @a = [1, 2], [3, 4];
    my %h = @a.map({ $_[0] => $_[1] });
    %h<1> = 9;
    is-deeply @a, [[1, 2], [3, 4]], 'an element of the topic as the value is copied';
    is-deeply %h, %(1 => 9, 3 => 4), 'and the hash has it';
}

{
    my @a = [1, 2],;
    my %h = @a.map({ a => $_[7] });
    is @a[0].elems, 2, 'reading past the end of the topic does not extend it';
    nok %h<a>.defined, 'and gives an undefined value';
}

{
    my %h = ((1, 2), 3..4, [5, 6]).map({ $_[0] => $_ });
    is-deeply %h.sort(*.key).map(*.value).List, ((1, 2), 3..4, [5, 6]), 'other kinds of topic';
    is %h<1>.VAR.^name, 'Scalar', 'an element holds its list in a Scalar';
}

{
    class Row { has @.v; method AT-POS($i) { @!v[$i] } }
    my %h = (Row.new(v => (1, 2)), Row.new(v => (3, 4))).map({ $_[0] => $_[1] });
    is-deeply %h, %(1 => 2, 3 => 4), 'a class with its own AT-POS';
}

{
    my @a = 1, 2, 3;
    my %h = @a.map({ next if $_ == 2; $_ => $_ });
    is-deeply %h, %(1 => 1, 3 => 3), 'next';
    %h = @a.map({ last if $_ == 2; $_ => $_ });
    is-deeply %h, %(1 => 1), 'last';
}

{
    # One block, once for a hash and once for a list.
    my &f = { $_[0] => $_ };
    my @a = [1, 2],;
    my %h = @a.map(&f);
    my @p = @a.map(&f);
    @p[0].value = 3;
    is @p[0].value, 3, 'the Pairs of a list hold a container';
    is-deeply %h, %(1 => [1, 2]), 'those of a hash do not';
}

{
    my @got;
    for ^2 -> $i {
        my $k = $i * 10;
        my %h = [1, 2].map({ $k + $_ => $_ });
        @got.push: %h.keys.sort.join(' ');
    }
    is-deeply @got, ['1 2', '11 12'], 'a captured variable in the key';
}

{
    $_ = 42;
    my %h = [1, 2].map({ $_ => $_ });
    is $_, 42, 'the outer topic is as it was';
    my Int %t = [1, 2].map({ $_ => $_ });
    is-deeply %t.values.sort.List, (1, 2), 'a typed hash';
}
