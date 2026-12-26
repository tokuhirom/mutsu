use Test;

# `:delete` names an element of a Set, Bag or Mix by the object itself, not by
# its string.

plan 27;

class Node { has $.n }
my $x = Node.new(n => 1);
my $y = Node.new(n => 2);

{
    my SetHash $set;
    $set{$x} = 1;
    $set{$y} = 1;
    is-deeply $set{$x}:delete, True, 'an object key of a SetHash';
    is $set.elems, 1, '... is gone';
    nok $set{$x}:exists, '... and no longer exists';
    ok $set{$y}:exists, '... the other stays';
}
{
    my %bag is BagHash;
    %bag{$x} = 3;
    is %bag{$x}:delete, 3, 'an object key of a BagHash';
    is %bag.elems, 0, '... is gone';
    my %mix is MixHash;
    %mix{$x} = 1.5;
    is %mix{$x}:delete, 1.5, 'an object key of a MixHash';
    is %mix.elems, 0, '... is gone';
}
{
    my $set = SetHash.new(Int, Str);
    is-deeply $set{Int}:delete, True, 'a type object as the key';
    is $set.elems, 1, '... is gone';
    my &code = { 5 };
    $set{&code} = 1;
    is-deeply $set{&code}:delete, True, 'code as the key';
}
{
    my %sets = a => SetHash.new($x);
    is-deeply %sets<a>{$x}:delete, True, 'in an element of a hash';
    is %sets<a>.elems, 0, '... is gone';
}
{
    class Holder {
        has $.set = SetHash.new;
        has %.bag is BagHash;
        has $.fixed = set(<a b>);
        has SetHash $!own;
        method add($k) { $!own{$k} = 1 }
        method drop($k) { $!own{$k}:delete }
        method count { $!own.elems }
    }
    my $holder = Holder.new;
    $holder.set{$x} = 1;
    is-deeply $holder.set{$x}:delete, True, 'through an accessor';
    is $holder.set.elems, 0, '... is gone';
    $holder.set<word> = 1;
    is-deeply $holder.set<word>:delete, True, 'a word through an accessor';
    is $holder.set.elems, 0, '... is gone';
    $holder.bag{$x} = 2;
    is $holder.bag{$x}:delete, 2, 'through the accessor of a `%.` attribute';
    is $holder.bag.elems, 0, '... is gone';
    $holder.add($x);
    $holder.add($y);
    is-deeply $holder.drop($x), True, 'in a private attribute';
    is $holder.count, 1, '... is gone';
    throws-like { $holder.fixed<a>:delete }, X::Assignment::RO,
        'an immutable Set behind an accessor refuses';
    is $holder.fixed.elems, 2, '... and keeps its elements';
}
{
    sub fixed { set(<a b>) }
    throws-like { fixed()<a>:delete }, X::Assignment::RO, 'one that a call returns, too';
    sub drop(SetHash $s, $k) { $s{$k}:delete }
    my $set = SetHash.new($x);
    is-deeply drop($set, $x), True, 'through a parameter';
    is $set.elems, 0, '... is gone';
    my $many = SetHash.new($x, $y);
    is-deeply ($many{$x, $y}:delete), (True, True), 'a slice of object keys';
}
