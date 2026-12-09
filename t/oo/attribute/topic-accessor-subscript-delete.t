use Test;

# `.attr{$k}:delete` / `.attr[$i]:delete` (and `= v`, `++`) through an
# accessor on a `for` topic: the topic reaches the lowering as the container
# it aliases, which the accessor call has to read through (Alma's
# `Alma::OpScope.install`).

plan 10;

class P { has %.ops; has @.l }

{
    my @ps = P.new(:ops(a => 1, b => 2)), P.new(:ops(a => 3));
    for @ps { .ops{'a'}:delete }
    is-deeply @ps.map(*.ops.keys.sort.List).List, (('b',), ()), ':delete through a for topic';
}

{
    my $p = P.new(:ops(a => 1));
    for $p { $_.ops{'a'}:delete }
    is-deeply $p.ops, {}, ':delete through an explicit $_';
}

{
    my $p = P.new(:ops(a => 1));
    my $got;
    for $p { $got = .ops{'a'}:delete }
    is $got, 1, ':delete through a topic returns the removed value';
}

{
    my $p = P.new(:ops(a => 1));
    for $p { .ops{'b'} = 5 }
    is-deeply $p.ops, {a => 1, b => 5}, 'element assignment through a topic';
}

{
    my $p = P.new(:ops(a => 1));
    for $p { .ops<a>++ }
    is-deeply $p.ops, {a => 2}, 'element increment through a topic';
}

{
    my $p = P.new(:l(1, 2, 3));
    for $p { .l[0]:delete }
    is $p.l.raku, '[Any, 2, 3]', 'an interior array delete leaves a hole that reads (Any)';
    nok $p.l[0]:exists, 'the hole does not exist';
    is ($p.l[2]:delete), 3, 'a trailing delete returns the element';
    is $p.l.elems, 2, 'a trailing delete shrinks the array';
}

{
    my $p = P.new(:l(1, 2));
    is ($p.l[9]:delete), Any, 'a delete past the end answers the element type';
}
