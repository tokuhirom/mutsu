use Test;

# A `state $s` of a `.map` or `.grep` block that runs element by element is
# not the `$s` around it (#26027).

plan 11;

{
    my $s = (1, 2, 3).map({ state $s = 0; $s++; $_ }).iterator;
    is $s.pull-one, 1, 'the first element';
    nok $s ~~ Int, 'the iterator is still in its variable';
    is $s.pull-one, 2, 'the second element';
}
{
    my $s = 7;
    my $i = (1, 2, 3).map({ state $s = 0; $s++; $s * 10 }).iterator;
    is $i.pull-one, 10, 'the state of the block';
    is $i.pull-one, 20, 'it lives on between two elements';
    is $s, 7, 'the variable around a .map block';
}
{
    my $s = 7;
    my $i = (1, 2, 3).grep({ state $s = 0; $s++; True }).iterator;
    $i.pull-one;
    is $s, 7, '... a .grep block';
}
{
    my $s = 7;
    my $l = (1, 2, 3).map({ state $s = 0; $s++; $_ });
    is $l[0], 1, 'an element by its index';
    is $s, 7, '... and the variable around';
}
{
    my @s = 7, 8;
    my $i = (1, 2, 3).map({ state @s; @s.push($_); @s.elems }).iterator;
    $i.pull-one;
    is $i.pull-one, 2, 'a state array';
    is-deeply @s, [7, 8], '... and the array around';
}
