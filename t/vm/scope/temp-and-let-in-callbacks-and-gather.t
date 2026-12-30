use Test;

# `temp` and `let` in a block that is not called as a plain routine: the body
# of a `gather`, which can stop in the middle, and the block of `map`, `grep`,
# `sort` and `first`.

plan 24;

{
    my $x = 5;
    my @r = gather { temp $x = 9; take $x + 0; take 2 };
    is-deeply @r, [9, 2], 'a gather sees its temp value';
    is $x, 5, 'and the variable has its old value after the gather';
}

{
    my $x = 5;
    my @r := (gather { temp $x = 9; take 1; take 2 }).cache;
    is @r[0], 1, 'the first value of a lazy gather';
    is $x, 9, 'the temp value stays while the gather is suspended';
    is @r[1], 2, 'the second value';
    is $x, 9, 'the gather has not ended at its last take';
    is @r.elems, 2, 'the gather ends';
    is $x, 5, 'which gives the variable its old value';
}

{
    my $x = 5;
    my $taken = 0;
    my @r = gather { if True { temp $x = 9; $taken++; take 1; take $x + 0 }; take $x + 0 };
    is-deeply @r, [1, 9, 5], 'temp in a nested block with a take in it';
    is $taken, 1, 'the nested block runs once';
}

{
    my $x = 5;
    my @r = gather { try { temp $x = 9; take 1; take $x + 0 }; take $x + 0 };
    is-deeply @r, [1, 9, 5], 'temp in a try with a take in it';
}

{
    my $x = 5;
    my @r = gather { for 1..2 { temp $x = $_; take $x + 0 } };
    is-deeply @r, [1, 2], 'temp in a loop of a gather';
    is $x, 5, 'and each pass gives the old value back';
}

{
    my $x = 5;
    try { (gather { temp $x = 9; take 1; die 'x' }).eager };
    is $x, 5, 'a gather that dies gives the old value back';
}

{
    my $x = 5;
    try { (gather { let $x = 9; take 1; die 'x' }).eager };
    is $x, 5, 'a let in a gather that dies';
}

{
    my $x = 5;
    my \e = $x;
    my @r = gather { temp e = 9; take $x + 0 };
    is-deeply @r, [9], 'temp of a term from outside the gather';
    is $x, 5, 'and its variable has the old value again';
}

{
    my @a = 1, 2;
    my @r = gather { temp @a = 3, 4, 5; take @a.elems };
    is-deeply @r, [3], 'temp of an array in a gather';
    is-deeply @a, [1, 2], 'the array has its old elements';
}

{
    my $x = 5;
    my @r = (1, 2).map({ temp $x += 1; $x + 0 });
    is-deeply @r, [6, 6], 'each call of a map block starts from the old value';
    is $x, 5, 'after map';
    @r = (1, 2).grep({ temp $x += 1; $x == 6 });
    is-deeply @r, [1, 2], 'the same in grep';
    @r = (2, 1).sort({ temp $x += 1; $_ });
    is $x, 5, 'after sort';
    (1, 2).first({ temp $x += 1; $_ == 2 });
    is $x, 5, 'after first';
}
