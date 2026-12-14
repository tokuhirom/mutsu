use Test;

plan 6;

# An unlabeled `last` that leaves a gather body ends the gather with what it
# took so far; it does not leave a loop around the gather (#22015).
{
    my @a;
    for 1..3 { @a.push: (gather { take 1; last; take 2 }).elems }
    is-deeply @a, [1, 1, 1], 'last in a gather body does not leave the outer for';
}

{
    my $n = 0;
    for 1..3 { my @x = gather { take 1; last; take 2 }; $n++ }
    is $n, 3, 'an eager gather assignment in a loop keeps looping';
}

is-deeply (gather { take 1; last; take 2 }).List, (1,), 'last at top level ends the gather';

is-deeply (gather { take $_ for 1..3; last; take 5 }).List, (1, 2, 3),
    'last after a statement-modifier for ends the gather';

is-deeply (gather { for 1..3 { take $_; last }; take 9 }).List, (1, 9),
    'a last caught by a loop inside the body leaves only that loop';

{
    my @seen;
    for gather { take 1; last; take 2 } { @seen.push: $_ }
    is-deeply @seen, [1], 'a for over a lazily pulled gather stops at its last';
}
