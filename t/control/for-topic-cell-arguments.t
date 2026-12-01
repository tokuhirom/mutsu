say '1..4';

{
    my &change = -> $item is rw { $item ~= '!' };
    my @items = 'a', 'b';
    my \values = @items.values;
    for values { change($_) }
    say (@items.join(',') eq 'a!,b!' ?? 'ok' !! 'not ok') ~ ' 1 - named pointy call writes through topic cells';
}

{
    my &change = -> $item is rw { $item ~= '!' };
    my @items = 'a', 'b';
    my \values = @items.values;
    for values { (&change)($_) }
    say (@items.join(',') eq 'a!,b!' ?? 'ok' !! 'not ok') ~ ' 2 - explicit code-variable call keeps the alias';
}

{
    my @items = 'a', 'b';
    for @items { my $alias := $_; $alias ~= '?' }
    say (@items.join(',') eq 'a?,b?' ?? 'ok' !! 'not ok') ~ ' 3 - scalar bind of a for topic keeps its cell';
}

{
    my @items = 'a', 'b';
    my \values = @items.values;
    for values { my $alias := $_; $alias ~= '?' }
    say (@items.join(',') eq 'a?,b?' ?? 'ok' !! 'not ok') ~ ' 4 - scalar bind from a sigilless Seq keeps its cell';
}
