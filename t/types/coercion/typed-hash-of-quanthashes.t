use Test;

# `my Bag %h` is a plain hash whose values are Bags.

plan 21;

for Bag => bag(1), Set => set(1), Mix => mix(1),
    BagHash => BagHash.new(1), SetHash => SetHash.new(1) -> $p {
    my %h := Hash[::($p.key)].new;
    %h<a> = $p.value;
    is-deeply %h<a>, $p.value, "a {$p.key} in a typed hash";
}
{
    my Bag %h;
    %h<a> = bag(1);
    is-deeply %h<a>, bag(1), 'my Bag %h';
    is %h.keys, 'a', '... has the key as it was written';
    %h<a b> = bag(2), bag(3);
    is-deeply %h<b>, bag(3), '... and takes a slice';
}
{
    my Set %h;
    %h<a> //= set(1);
    is-deeply %h<a>, set(1), '//= on a missing element';
    sub store(%x) { %x<b> = set(2) }
    store(%h);
    is-deeply %h<b>, set(2), 'a store through a parameter';
    is %h.keys.sort.join(','), 'a,b', '... under the same kind of key';
}
{
    my BagHash $b;
    $b<x> = 3;
    is $b<x>, 3, 'a $-variable of type BagHash is the bag itself';
    my %b is BagHash;
    %b<x> = 3;
    is %b<x>, 3, '... and so is a %-variable that is one';
}
{
    class Shelf {
        has Map %.maps;
        has %.any{Int};
        has Hash[Int] %.counts;
        has Int %.n;
    }
    my $s = Shelf.new;
    $s.maps<a> = Map.new((x => 1));
    is $s.maps<a><x>, 1, 'a Map stored through an accessor';
    $s.any{1} = {x => 1};
    is $s.any{1}<x>, 1, 'a hash stored in an object hash';
    $s.counts<a> = Hash[Int].new((x => 1));
    is $s.counts<a><x>, 1, 'a typed hash stored in a hash of them';
    dies-ok { $s.n<a> = {x => 1} }, 'a hash is no Int';
    dies-ok { $s.n<a><b> = 1 }, '... nor is the one a nested subscript makes';
}
{
    my subset Small of Int where * < 5;
    my Small @s = 3, 4, 2;
    dies-ok { @s»++ }, '»++ stops at the element it cannot store';
    is @s, '4 4 2', '... and the ones before it are stepped';
    my Small @t = 3, 4, 2;
    try { ++«@t };
    is @t, '4 4 2', '++« too';
}
