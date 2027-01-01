use Test;

# A `.map` block that ends in its topic (`{ $n++; $_ }`) answers the element's
# own container, also when a `for` pulls one element at a time.

plan 28;

my $n = 0;

{
    my @a = 1, 2, 3, 4;
    for @a.map({ $n++; $_ }) { $_ = $_ * 10 }
    is-deeply @a, [10, 20, 30, 40], 'a for writes the elements';
    is $n, 4, 'the block ran once an element';
    for @a.map({ $n++; $_ }) -> $v is rw { $v++ }
    is-deeply @a, [11, 21, 31, 41], 'through an rw parameter';
    for @a.map({ my $y = $_; $n += $y; $_ }) { $_ = 0 }
    is-deeply @a, [0, 0, 0, 0], 'after a declaration in the block';
    is $n, 8 + 11 + 21 + 31 + 41, 'the block read the values';
}

{
    my @a = 1, 2, 3;
    my $r := @a[1];
    for @a.map({ $n++; $_ }) { $_ = 7 }
    is $r, 7, 'an element that is a container already';
}

{
    my Int @a = 1, 2, 3;
    throws-like { for @a.map({ $n++; $_ }) { $_ = 'x' } }, X::TypeCheck::Assignment,
        'a typed element checks the write';
    is-deeply @a, (my Int @ = 1, 2, 3), 'and keeps its value';
}

{
    my @a = [1, 2], [3], 4;
    my $seen = '';
    for @a.map({ $n++; $_ }) { $seen ~= .raku ~ ';'; $_ = 0 }
    is $seen, '$[1, 2];$[3];4;', 'nested arrays stay items';
    is-deeply @a, [0, 0, 0], 'and are replaced';
}

{
    my $seen = '';
    for (1, (2, 3), 'x').map({ $n++; $_ }) { $seen ~= .raku ~ ';' }
    is $seen, '1;(2, 3);"x";', 'the items of a list';
    dies-ok { for (1, 2).map({ $n++; $_ }) { $_ = 5 } }, 'have no container to write';
}

{
    my ($x, $y) = 1, 2;
    for ($x, $y).map({ $n++; $_ }) { $_ = 9 }
    is-deeply ($x, $y), (9, 9), 'the variables of a list do';
}

{
    my @a = 1, 2, 3;
    my $c = 0;
    my $seen = '';
    for @a.map({ $c++; $_ }) { @a[2] = 77 if $c == 1; $seen ~= "$_ " }
    is $seen, '1 2 77 ', 'an element written before its pull';
    $c = 0;
    $seen = '';
    for @a.map({ $c++; $_ }) { @a.push(5) if $c == 1; $seen ~= "$_ " }
    is $seen, '1 2 77 5 ', 'an element added while the loop runs';
}

{
    my @a = 1, 2, 3;
    for @a.map({ $n++; $_ }).map({ $n++; $_ }) { $_ = 4 }
    is-deeply @a, [4, 4, 4], 'a map over a map';
    my $inner = 0;
    for @a.map({ $n++; $_ }) { $inner += $_ for @a.map({ $n++; $_ }); $_ = 1 }
    is-deeply @a, [1, 1, 1], 'a map inside the loop over one';
    is $inner, 12 + 9 + 6, 'which saw the writes';
}

{
    my @a = 1, 2, 3, 4;
    my $c = 0;
    my $seen = '';
    for @a.map({ next if ++$c == 2; $_ }) { $seen ~= "$_ "; $_ = 0 }
    is $seen, '1 3 4 ', 'next';
    is-deeply @a, [0, 2, 0, 0], 'skips one element';
    $c = 0;
    for @a.map({ last if ++$c == 3; $_ }) { $_ = 8 }
    is-deeply @a, [8, 8, 0, 0], 'last ends the map';
}

{
    my @a = 1, 2;
    my $it = @a.map({ $n++; $_ }).iterator;
    my $first := $it.pull-one;
    $first = 6;
    is-deeply @a, [6, 2], 'pull-one hands out the container';
    my $head := @a.map({ $n++; $_ }).head;
    $head = 3;
    is-deeply @a, [3, 2], 'so does head';
}

{
    my @a = 1, 2;
    for @a.map({ $n++; ($_, $n) }) { $_[0] = 5 }
    is-deeply @a, [5, 5], 'a list of the topic, one element at a time';
    my @r = @a.map({ $n++; $_ });
    @r[0] = 1;
    is-deeply @a, [5, 5], 'an array of the results copies them';
    my @kept;
    @kept.push($_) for @a.map({ $n++; $_ });
    @kept[0] = 0;
    is-deeply @a, [5, 5], 'so does a push';
    my $total = 0;
    $total += $_ for @a.map({ $n++; $_ });
    is $total, 10, 'a read-only loop';
}

{
    sub each-of(\list) { list.map({ $n++; $_ }) }
    my @a = 1, 2;
    for each-of(@a) { $_ = 5 }
    is-deeply @a, [5, 5], 'an array reached through a raw parameter';
}
