use Test;

# A loop kernel's `@a[$i] = $v` writes through the array node its entry
# resolved once for the run (#19848), not through the slot and its binding
# cell per store. Every store must still land where the interpreter puts it,
# including when the array grows under the run, when two arrays are stored,
# and when the array is re-seated between two runs of the same loop.

plan 9;

{
    my @backing = 0 xx 8;
    my @a := @backing;
    for ^1000 -> $i { @a[$i +& 7] = $i }
    is @backing.join(','), '992,993,994,995,996,997,998,999', 'stores through a := bound array';
}

{
    my @a = 0 xx 4;
    for ^100 -> $i { @a[$i +& 3] = $i * 2 }
    is @a.join(','), '192,194,196,198', 'stores into a plain array';
}

{
    my @a;
    for ^50 -> $i { @a[$i] = $i }
    is @a.elems, 50, 'appending stores grow the array under the run';
    is @a[49], 49, '... and the last append lands';
}

{
    my @a;
    for ^4 -> $i { @a[$i * 2] = $i }
    is @a.raku, '[0, Any, 1, Any, 2, Any, 3]', 'a store past the end leaves holes';
}

{
    my @a = 0 xx 4;
    my @b = 0 xx 4;
    for ^40 -> $i { @a[$i +& 3] = $i; @b[3 - ($i +& 3)] = $i * 10 }
    is "{@a.join(',')}|{@b.join(',')}", '36,37,38,39|390,380,370,360', 'two stored arrays';
}

{
    my @a = 0e0 xx 2;
    for ^10 -> $i { @a[$i +& 1] = $i * 0.5e0 }
    is-deeply @a, [4e0, 4.5e0], 'Num stores';
}

{
    my $x = 0;
    my @a = 0 xx 2;
    @a[0] := $x;
    for ^10 -> $i { @a[$i +& 1] = $i }
    is $x, 8, 'a store to a bound element writes through to the bound variable';
}

{
    sub fill(@a, $n) { for ^$n -> $i { @a[$i +& 3] = $i } }
    my @first = 0 xx 4;
    fill(@first, 100);
    my @second = 0 xx 4;
    fill(@second, 6);
    is "{@first.join(',')}|{@second.join(',')}", '96,97,98,99|4,5,2,3',
        'each run writes the array it was entered with';
}
