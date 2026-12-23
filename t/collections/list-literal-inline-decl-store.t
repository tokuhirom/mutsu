use Test;

plan 12;

# An inline declaration inside a list literal denotes the freshly-declared
# variable's own container, so a subscript store through the list writes
# that variable, not a fresh copy (#7556 section F).

{
    my $a = 1;
    (my $x = $a, 6)[0] = 10;
    is $x, 10, 'the declared element is written through';
    is $a, 1, 'and the source it was initialized from is untouched';
}

{
    my $a = 1;
    (6, my $x = $a)[1] = 20;
    is $x, 20, 'works at a non-zero index too';
}

{
    my $b = 2;
    my $c = 3;
    (my $y = $b, my $z = $c)[1] = 99;
    is $y, 2, 'a non-targeted inline declaration keeps its initial value';
    is $z, 99, 'and the targeted one is overwritten';
}

{
    (my $w)[0] = 42;
    is $w, 42, 'an uninitialized inline declaration is still writable';
}

{
    my @called;
    sub f($n) { @called.push($n); $n }
    my $x = 1;
    (f(1), $x, f(2))[1] = 5;
    is $x, 5, 'a variable among calls is written';
    is-deeply @called, [1, 2], 'and the calls around it still run';
}

{
    (my $x = 1, 7, my $y = 2)[0, 2] = 8, 9;
    is "$x $y", '8 9', 'a slice writes the variables it declares';
    my $p;
    my $q = 0;
    ($p, $q++)[0,] = 4,;
    is "$p $q", '4 1', 'a slice runs the elements it does not write';
}

# What must keep failing: a genuine literal element still refuses the store.
{
    my $lit = (1, 2);
    throws-like { $lit[0] = 5 }, X::Assignment::RO,
        message => 'Cannot modify an immutable List ((1 2))',
        'a plain literal list element is still refused';
}

{
    my $a = 1;
    my $b = 2;
    (my $x = $a, $b)[0] = 10;
    is $b, 2, 'a plain variable sibling element is unaffected by the fix';
}
