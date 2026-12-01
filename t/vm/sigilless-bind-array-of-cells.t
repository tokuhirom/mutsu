use Test;

# An Array whose elements are all container cells (each one a `for` loop's
# rw topic was bound to) is still an ordinary Array, not a slice lvalue:
# binding it to a raw parameter binds the Array itself. It used to be
# re-homed in a copy flagged as a bound slice, so a `push` through the
# parameter was lost.

plan 9;

{
    my %h = a => [1, 2];
    for %h<a>.list { $_++ }
    sub p(\x) { x.push(9); x.WHICH }
    my $which = p(%h.list[0].value);
    is-deeply %h<a>, [2, 3, 9], 'push through a raw parameter reaches the array';
    ok $which eq %h<a>.WHICH, 'the raw parameter is the array itself';
}

{
    my @a = 1, 2;
    for @a { $_++ }
    sub s(\x) { x = (5, 6, 7) }
    s(@a);
    is-deeply @a, [5, 6, 7], 'whole-array assignment through a raw parameter replaces';
}

# The slices that are lvalues still distribute a whole-value assignment.
{
    sub f(\x) { x = (7, 8) }
    my %h = a => 1, b => 2;
    f(%h<a b>);
    is-deeply %h, {a => 7, b => 8}, 'hash slice argument';
    my @a = 1, 2, 3;
    f(@a[0, 1]);
    is-deeply @a, [7, 8, 3], 'array slice argument';
    my @n = [1, 2], [3, 4];
    f(@n[*; 0]);
    is-deeply @n, [[7, 2], [8, 4]], 'multi-dimensional slice argument';
    my %d = a => {x => 1, y => 2};
    f(%d<a>{'x', 'y'});
    is-deeply %d, {a => {x => 7, y => 8}}, 'chained hash slice argument';
    my $h = {x => 1, y => 2};
    f($h{'x', 'y'});
    is-deeply $h, {x => 7, y => 8}, 'slice of a hash held in a scalar';
}

# The array a type dispatcher sees is still the plain Array it was.
{
    use nqp;
    my %h = a => [1, 2];
    for %h<a>.list { $_++ }
    sub kinds(\obj) { with obj { nqp::istype($_, Positional) && !nqp::istype($_, Associative) } }
    ok kinds(%h.list[0].value), 'nqp::istype on the bound array';
}
