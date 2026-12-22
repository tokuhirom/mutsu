use Test;

# #22971: assigning to a hash's zen slice is the hash's own list assignment,
# so an initializer with a dangling key dies as `%h = 1` does.

plan 8;

my $odd = rx/^ 'Odd number of elements found where hash initializer expected'/;

{
    my %h;
    throws-like { %h{} = 1 }, X::Hash::Store::OddNumber, message => $odd, '%h{} = 1 dies';
    is-deeply %h, {}, 'and leaves the hash empty';
}

{
    my %h;
    %h{} = 1, 2;
    is-deeply %h, {1 => 2}, 'an even list fills the hash';
    is-deeply (%h{} = a => 1), {a => 1}, 'a Pair replaces the contents';
}

{
    my $h = {};
    throws-like { $h{} = 1 }, X::Hash::Store::OddNumber, message => $odd, 'a hash in a scalar dies too';
}

{
    sub f(\x) is raw { x }
    my %h;
    throws-like { f(%h) = 1 }, X::Hash::Store::OddNumber, message => $odd,
        'a raw routine returning the hash dies too';
    f(%h) = b => 2;
    is-deeply %h, {b => 2}, 'and a Pair still stores through it';
}

{
    my @a;
    @a[] = 1, 2;
    is-deeply @a, [1, 2], 'an array zen slice assigns the array';
}
