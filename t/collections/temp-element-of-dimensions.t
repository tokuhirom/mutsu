use Test;

# `temp`/`let` on an element named by several dimensions, and the value a
# temporized new element goes back to.
plan 9;

{
    my @g = [1, 2], [3, 4];
    { temp @g[0;1] = 9; is @g[0;1], 9, 'temp @g[0;1] = 9 stores' }
    is @g[0;1], 2, 'and restores';
    { temp @g[1;0] += 5; is @g[1;0], 8, 'temp @g[1;0] += 5 stores' }
    is @g[1;0], 3, 'and restores';
    try { let @g[0;0] = 7; die }
    is @g[0;0], 1, 'let restores after a failure';
    { let @g[0;0] = 7; True }
    is @g[0;0], 7, 'and keeps the value after a success';
}

{
    my @g = [1, 2], [3, 4];
    my $i = 0;
    { temp @g[$i;1] = 9; $i = 1 }
    is @g.raku, '[[1, 2], [3, 4]]', 'the subscript is evaluated once';
}

{
    my Int @a = 1, 2;
    { temp @a[1] = 5 }
    is-deeply @a.List, (1, 2), 'an element of a typed array is restored';
    my Int %h;
    { temp %h<z> = 5 }
    is-deeply %h<z>, Int, 'a new element of a typed hash goes back to the type';
}
