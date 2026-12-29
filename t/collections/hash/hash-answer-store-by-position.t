use Test;

# `EXPR[0] = v` for an EXPR that answers a hash: a hash is its own one element,
# so the container it came in is assigned, and no key `0` is made.

plan 9;

{
    my @o = {a => 1}, {b => 1};
    @o.tail[0] = 9;
    is-deeply @o, [{a => 1}, 9], 'the element a method answers';
    my @p = {a => 1}, {b => 1};
    @p.tail[*-1] = 9;
    is-deeply @p, [{a => 1}, 9], '... by an index from the end';
    throws-like { @p.head[1] = 9 }, X::OutOfRange, 'any other index is out of range';
    is-deeply @p[0], {a => 1}, '... and the hash stays';
}
{
    my $h = {a => 1};
    sub f is rw { $h }
    throws-like { f()[1] = 9 }, X::OutOfRange, 'a variable a routine answers';
    f()[0] = 9;
    is $h, 9, '... is assigned by index 0';
}
{
    my %h = a => 1;
    sub f is rw { %h }
    throws-like { f()[0] = 9 }, X::Hash::Store::OddNumber, 'a hash a routine answers takes pairs';
    f()[0] = (b => 2);
    is-deeply %h, (my % = b => 2), '... and is assigned as a whole';
    throws-like { f()[1] = 9 }, X::OutOfRange, '... by index 0 only';
}
