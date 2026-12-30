use Test;

plan 21;

# The Pairs of a hash hold the containers of its elements. An `@` or `%` name
# bound to such a value takes the Array or the Hash in it, not the item, and a
# hyper method call goes over its elements.

my %h = a => [1, 2];

for %h.pairs {
    my @x := .value;
    is @x.VAR.^name, 'Array', 'the name is bound to the Array';
    my @seen;
    @seen.push($_) for @x;
    is-deeply @seen, [1, 2], 'a loop goes over the elements';
    is (@x, 1).flat.elems, 3, '.flat goes into it';
    is [@x].elems, 2, 'so does the array composer';
    is @x.map({ "<$_>" }).join, '<1><2>', 'and .map';
}

for %h.sort -> $m {
    my @x := $m.value;
    my @c = |@x, 9;
    is-deeply @c, [1, 2, 9], 'a slip of it, from a sorted hash';
    is-deeply $m.value>>.succ, [2, 3], '>>.method goes over the elements';
    my @s = $m.value>>.succ;
    is @s.elems, 2, 'and answers one result for each';
}

{
    my %n = a => [[1, 2], [3, 4]];
    for %n.sort {
        my @sums = .value>>.sum;
        is-deeply @sums, [3, 7], '>>.sum of a list of lists';
        my @first = .value[0]>>.Int;
        is-deeply @first, [1, 2], '>>. on an element of the value';
    }
    is-deeply %n.pairs.map(*.value>>.sum).head.Array, [3, 7], 'in a WhateverCode';
}

{
    my %w = a => { x => 1, y => 2 };
    for %w.pairs {
        my %x := .value;
        is %x.elems, 2, 'a % name bound to the Hash';
        my $n = 0;
        $n++ for %x;
        is $n, 2, 'a loop goes over its pairs';
        is (%x,).flat.elems, 2, 'and .flat into it';
    }
}

{
    my %k = a => [1, 2];
    my @x := %k.pairs[0].value;
    @x[0] = 9;
    is-deeply %k<a>, [9, 2], 'a store through the name reaches the hash';
    @x.push(3);
    is-deeply %k<a>, [9, 2, 3], 'and so does a push';
}

{
    my %l = a => (1, 2);
    my @x := %l.pairs[0].value;
    is @x.elems, 2, 'a List';
    is-deeply %l.pairs[0].value>>.succ, (2, 3), '>>.method on a List';
}

{
    my $item = [1, 2];
    my @x := $item;
    is (@x, 1).flat.elems, 3, 'the same for a scalar variable';
    is-deeply $item>>.succ, [2, 3], '>>.method on a scalar variable';
    my $n = 0;
    $n++ for %h.pairs[0].value;
    is $n, 1, 'the value itself is still an item';
}
