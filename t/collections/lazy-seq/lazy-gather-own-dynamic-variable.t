use Test;

# A dynamic variable that the body of a lazy `gather` declares stays the body's
# own, whatever variable of the name the code that pulls the next element has.
# One that it does not declare is always that of the current puller.

plan 15;

sub g { $*A // "none" }
sub n { @*B.elems }
sub made { my $*A = 7; gather { take g; take $*A // "none" } }

{
    my $*A = 5;
    is-deeply (lazy gather { my $*A = 3; take 0; take g; take $*A })[^3], (0, 3, 3),
        'a variable of the body';
    is-deeply (lazy gather { take g; my $*A = 3; take g; take g })[^3], ("none", 3, 3),
        'declared after the first take, and not set before that';
    is-deeply (lazy gather {
        { my $*A = 1; take g };
        take g;
        my $*A = 2;
        take g;
        { my $*A = 3; take g; take g };
        take g;
        for 7, 8 { my $*A = $_; take g };
        take g;
    })[^9], (1, "none", 2, 3, 3, 2, 7, 8, 2), 'with blocks and loops that have their own';
    is $*A, 5, 'the variable of the puller is unchanged';
}
{
    my @*B = 1, 2;
    is-deeply (lazy gather { my @*B = 1; take 0; take n; @*B.push(4); take n })[^3], (0, 1, 2),
        'an array of the body';
    is-deeply @*B, [1, 2], 'the array of the puller is unchanged';
}
{
    my $*A = 5;
    is-deeply (lazy gather { my ($*A, $*C) = 1, 2; take g; take $*C; take g })[^3], (1, 2, 1),
        'variables of a list declaration';
}
{
    my @l = lazy gather { take g; take g; take g };
    my @seen;
    { my $*A = 1; @seen.push: @l[0] }
    { my $*A = 2; @seen.push: @l[1] }
    @seen.push: @l[2];
    is-deeply @seen, [1, 2, "none"], 'the variable of a puller is gone for the next one';
}
{
    my @l = lazy gather { do { my $*A = 1; take g; take g }; take g; take g };
    { my $*A = 5; is-deeply @l[^3], (1, 1, 5), 'the variable of a do block ends with it' }
    is @l[3], "none", 'and the puller has none after that';
}
{
    my @inner = lazy gather { my $*A = 1; take g; take g };
    is-deeply (lazy gather { my $*A = 3; take @inner[0]; take g; take @inner[1]; take g })[^4],
        (1, 3, 1, 3), 'a gather that pulls another';
}
{
    my @l = made;
    is-deeply @l, ["none", "none"], 'a variable of the routine that made the gather is not seen';
    my $*A = 5;
    is-deeply made.List, (5, 5), 'that of the puller is';
    my $l = made;
    is $l[0], 5, 'also when it is pulled one by one';
    { my $*A = 6; is $l[1], 6, 'from different places' }
}
