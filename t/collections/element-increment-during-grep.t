use Test;

# `.grep` turns the elements it finds into containers that its result shares.
# An increment that another thread stored in the element meanwhile must stay.

plan 4;

# Each of four threads increments ten elements of its own while the mainline
# greps the array. Answers how many of the rounds lost an increment.
sub rounds-that-lost(&round) {
    (^8).grep({ round() != 4000 }).elems
}

is rounds-that-lost({
    my @a = 0 xx 40;
    my @threads = (^4).map: -> $k {
        start { for ^1000 { @a[$k * 10 + $_ % 10]++ } }
    };
    for ^100 { @a.grep({ $_ >= 0 }).eager }
    await @threads;
    @a.sum
}), 0, 'a postfix ++ is not lost';

is rounds-that-lost({
    my @a = 0 xx 40;
    my @threads = (^4).map: -> $k {
        start { for ^1000 { ++@a[$k * 10 + $_ % 10] } }
    };
    for ^100 { @a.grep(* %% 2).eager }
    await @threads;
    @a.sum
}), 0, 'a prefix ++ is not lost';

is rounds-that-lost({
    my @a = 0 xx 40;
    my @threads = (^4).map: -> $k {
        start { for ^1000 { @a[$k * 10 + $_ % 10]-- } }
    };
    for ^100 { @a.grep({ $_ <= 0 }, :k).eager }
    await @threads;
    -@a.sum
}), 0, 'a -- is not lost';

is rounds-that-lost({
    my $a = [0 xx 40];
    my @threads = (^4).map: -> $k {
        start { for ^1000 { $a[$k * 10 + $_ % 10]++ } }
    };
    for ^100 { $a.grep({ $_ >= 0 }).eager }
    await @threads;
    $a.sum
}), 0, 'nor is one through an array in a scalar';
