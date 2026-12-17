use Test;

# #14633: a loop kernel answers `@a.elems` on an array the loop only reads
# from the array's element view. The entry checks that the built-in `.elems`
# answers the same length; every answer must be the ordinary call's.

plan 7;

{
    my @a = 1..10;
    my $t = 0;
    my $sum = 0;
    my int $i = 0;
    while $i < 1000 { $t = @a.elems; $sum = $sum + $t; $i = $i + 1 }
    is $t, 10, '@a.elems in a hot loop';
    is $sum, 10_000, 'every iteration saw the length';
}

{
    my @a = 1..10;
    my $sum = 0;
    my int $i = 0;
    while $i < 1000 { $sum = $sum + @a[$i % @a.elems]; $i = $i + 1 }
    is $sum, 5_500, '.elems next to an element read of the same array';
}

{
    my @a = 1..5;
    my $t = 0;
    my int $i = 0;
    while $i < 1000 {
        @a.push(1) if $i == 500;
        $t = @a.elems;
        $i = $i + 1;
    }
    is $t, 6, 'an array that grows mid-loop';
}

{
    my @a = <a b c>;
    my $t = 0;
    my int $i = 0;
    while $i < 1000 { $t = @a.elems; $i = $i + 1 }
    is $t, 3, 'an array of Str';
}

{
    my @a = 1, 2, 3;
    my @b = @a;
    my $t = 0;
    my int $i = 0;
    while $i < 1000 { $t = @a.elems + @b.elems; $i = $i + 1 }
    is $t, 6, 'two arrays';
}

# Last: the wrap stays on Array for the rest of the file.
{
    my @a = 1..4;
    Array.^find_method('elems').wrap(-> |c { 42 });
    my $t = 0;
    my int $i = 0;
    while $i < 1000 { $t = @a.elems; $i = $i + 1 }
    is $t, 42, 'a wrapped Array.elems answers its wrapper';
}
