use Test;

# A Pair, a named argument and an aggregate that hold an element of a mutable
# QuantHash write its weight.

plan 11;

{
    my $b = <a a>.BagHash;
    my $p = (a => $b<a>);
    $p.value = 9;
    is $b<a>, 9, 'a Pair writes the BagHash';
    $p.value++;
    is $b<a>, 10, '.value++ too';
}
{
    my $s = <a b>.SetHash;
    my $p = (a => $s<a>);
    $p.value = False;
    is-deeply $s, <b>.SetHash, 'a False through a Pair removes the key';
}
{
    my $b = (1.5 => 2).BagHash;
    my $p = (a => $b{1.5});
    $p.value++;
    is $b{1.5}, 3, 'a key that is no string keeps its type';
}
{
    my $b = <a a>.BagHash;
    sub f(:$x! is rw) { $x = 5 }
    f(x => $b<a>);
    is $b<a>, 5, 'a named "is rw" argument writes the BagHash';
    sub g(|c) { c<x> = 7 }
    g(x => $b<a>);
    is $b<a>, 7, 'a named argument in a Capture too';
    sub inner($x is rw) { $x = 4 }
    sub outer(|c) { inner(|c) }
    outer($b<a>);
    is $b<a>, 4, 'an argument passed on by |c is written';
    my %h = a => $b<a>;
    %h<a> = 1;
    is $b<a>, 4, 'a Hash made from the Pair has its own container';
}
{
    my $b = <a a>.BagHash;
    my @a;
    @a[0] := $b<a>;
    @a[0]++;
    is $b<a>, 3, '++ on an array element bound to a BagHash element';
    my %h;
    %h<x> := $b<a>;
    is ++%h<x>, 4, '++ on a hash element bound to it answers the new weight';
    is $b<a>, 4, '... and writes it';
}
