use Test;

# A dynamic variable that a block or a loop body declares ends with it, also
# when a lazy `gather` stopped in the body and went on later, or when a `start`
# block waited there.

plan 21;

sub g { $*A // "none" }

is-deeply (lazy gather { { my $*A = 3; take g; $*A = 4; take g }; take g })[^3], (3, 4, "none"),
    'a bare block';
is-deeply (lazy gather { { my $*A = 3; { my $*A = 4; take g; take g }; take g }; take g })[^4],
    (4, 4, 3, "none"), 'nested blocks';
is-deeply (lazy gather { { { my $*A = 1; take g }; my $*A = 3; take g; take g }; take g })[^4],
    (1, 3, 3, "none"), 'a block after a nested block';
is-deeply (lazy gather { try { my $*A = 3; take g; take g }; take g })[^3], (3, 3, "none"),
    'a try block';
is-deeply (lazy gather { for 1..2 { my $*A = $_; take g; take g }; take g })[^5],
    (1, 1, 2, 2, "none"), 'a for loop over a range';
is-deeply (lazy gather { for 1, 2 { my $*A = $_; take g; take g }; take g })[^5],
    (1, 1, 2, 2, "none"), 'a for loop over a list';
is-deeply (lazy gather { my $i = 0; while $i++ < 2 { my $*A = $i; take g; take g }; take g })[^5],
    (1, 1, 2, 2, "none"), 'a while loop';
is-deeply (lazy gather { loop (my $i = 0; $i < 2; $i++) { my $*A = $i; take g; take g }; take g })[^5],
    (0, 0, 1, 1, "none"), 'a C-style loop';
is-deeply (lazy gather { my $i = 0; repeat { my $*A = $i; take g; take g } while $i++ < 1; take g })[^5],
    (0, 0, 1, 1, "none"), 'a repeat loop';
is-deeply (lazy gather { for ^2 -> $x { my $*A = $x; for ^2 { take g }; take g }; take g })[^7],
    (0, 0, 0, 1, 1, 1, "none"), 'a loop in the body';
is-deeply (lazy gather { for 1, 2 { my $*A = $_; take g; last }; take g })[^2], (1, "none"),
    'a loop left by last';
is-deeply (lazy gather { my $*A = 9; for 1, 2 { my $*A = $_; take g; take g }; take g })[^5],
    (1, 1, 2, 2, 9), 'the variable of the gather block shows again';

sub h { for 1, 2 { my $*A = $_; take g; take g }; take g }
is-deeply (lazy gather { h; take g })[^6], (1, 1, 2, 2, "none", "none"), 'a loop in a called routine';

{
    my $*A = 5;
    is-deeply (lazy gather { for 1, 2 { my $*A = $_; take g; take g }; take g })[^5],
        (1, 1, 2, 2, 5), 'the variable of the puller does not replace that of the loop';
    is-deeply (lazy gather { { my $*A = 1; take g; take g }; take g })[^3], (1, 1, 5),
        'nor that of a block';
}

my @resumed = lazy gather { for 1, 2 { my $*A = $_; take g; take g }; take g };
{ my $*A = 7; is @resumed[1], 1, 'pulled where another variable of the name is' }
{ my $*A = 8; is @resumed[4], 8, 'after the loop, the variable of the last puller' }

# A loop over a lazy list ends its variables too.
{
    my @source = lazy gather { take 1; take 2 };
    my @seen;
    for @source { my $*A = $_; @seen.push: g }
    @seen.push: g;
    is-deeply @seen, [1, 2, "none"], 'a for loop over a lazy list';
    is-deeply (lazy gather { for @source { my $*A = $_; take g; take g }; take g })[^5],
        (1, 1, 2, 2, "none"), 'the same in a lazy gather';
}
{
    my $a = 5;
    my @source = lazy gather { take 1; take 2 };
    my @blocks;
    for @source { my $a = $_; @blocks.push: -> { $a } }
    is-deeply (@blocks.map({ $_() }).List, $a), ((1, 2), 5),
        'a plain variable is one of each iteration';
}

my $waited = start {
    my @seen;
    for 1, 2 { my $*A = $_; await Promise.in(0.01); @seen.push: g }
    { my $*A = 3; await Promise.in(0.01); @seen.push: g }
    @seen.push: g;
    @seen
};
is-deeply (await $waited), [1, 2, 3, "none"], 'a start block that waits in a loop and a block';
