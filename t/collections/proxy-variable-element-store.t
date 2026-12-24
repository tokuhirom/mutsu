use v6;
use Test;

# An element store through a variable bound to a `Proxy` goes into what the
# `Proxy` FETCHes; an empty one first STOREs a new container (#23584).

plan 9;

{
    my $held;
    my $p := Proxy.new(FETCH => -> $ { $held // Any }, STORE => -> $, \v { $held = v });
    $p[0] = 7;
    is-deeply $held, [7], 'an empty Proxy gets an Array';
    $p[1] += 2;
    $p[1]++;
    is-deeply $held, [7, 3], 'and is stored into after that';
}
{
    my $held;
    my $p := Proxy.new(FETCH => -> $ { $held // Any }, STORE => -> $, \v { $held = v });
    $p<a><b> = 7;
    $p<a><c>++;
    is-deeply $held, {a => {b => 7, c => 1}}, 'a chain of keys';
}
{
    my @a = [1, 2], [3, 4];
    my $p := Proxy.new(FETCH => -> $ { @a }, STORE => -> $, \v { flunk 'no STORE' });
    $p[1][0] = 8;
    $p[0;1] = 9;
    is-deeply @a, [[1, 9], [8, 4]], 'nested and multi-dimensional stores';
    $p[0, 1] = 5, 6;
    is-deeply @a, [5, 6], 'a slice';
    $p[2] //= 1;
    is-deeply @a, [5, 6, 1], 'a conditional store';
}
{
    my %h;
    my $p := Proxy.new(FETCH => -> $ { %h }, STORE => -> $, \v { flunk 'no STORE' });
    sub store { $p<a> = 1; $p<b><c> = 2 }
    store;
    is-deeply %h, {a => 1, b => {c => 2}}, 'from a routine';
    is $p<a>, 1, 'the variable still holds the Proxy';
}
{
    my $held;
    sub f is rw { Proxy.new(FETCH => -> $ { $held // Any }, STORE => -> $, \v { $held = v }) }
    f()[1] += 3;
    is-deeply $held, [Any, 3], 'through a call';
}
