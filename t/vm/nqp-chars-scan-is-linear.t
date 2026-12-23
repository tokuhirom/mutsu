use Test;
use nqp;

plan 7;

# `nqp::chars` used to copy its string argument and count it on every call,
# so nqp's idiomatic scanner loop --
#
#     nqp::while(nqp::islt_i($i, nqp::chars($s)), ...)
#
# -- which re-asks the length on every iteration, ran in O(n^2) (#9130).
# A long string now answers from its cached per-payload index.

is nqp::chars(''), 0, 'nqp::chars of the empty string';
is nqp::chars('hello'), 5, 'nqp::chars of a short ASCII string';
is nqp::chars('日本語'), 3, 'nqp::chars of a short non-ASCII string';

my $long = '日本語' x 200;
is nqp::chars($long), 600, 'nqp::chars of a long (cached) non-ASCII string';
is nqp::chars($long), 600, 'asking again answers the same';
is nqp::chars(12345), 5, 'nqp::chars stringifies a non-Str argument';

# The scan itself, timed at two sizes. The assertion is a *ratio* between two
# runs in one process, so machine speed cancels out. CI load does NOT fully
# cancel: under `prove -j8` on 4 cores the short run tends to finish inside
# one time slice while the long one is preempted, which inflated a linear 4x
# ratio past 9 (PR #22086's CI; locally 6.6-10 with the cores oversubscribed
# 3x). So the sizes are 8x apart -- linear ~8x, quadratic ~64x -- and the bar
# sits at 32. Three runs each, all the short ones first, still passed 32 once
# on a busy runner (PR #23405's CI): a load that sets in after the short runs
# slows only the long ones. So the two sizes take turns, ten times each, and
# the fastest of each counts.
sub scan-time(int $n --> Num) {
    my $s = 'a' x $n;
    my $t0 = now;
    my int $i = -1;
    my int $sum = 0;
    nqp::while(
      nqp::islt_i(++$i, nqp::chars($s)),
      ($sum = nqp::add_i($sum, 1))
    );
    (now - $t0).Num;
}

scan-time(5000);   # warm up, so the first timed run pays no one-off cost
my ($small, $large) = Inf, Inf;
for ^10 {
    $small min= scan-time(5000);
    $large min= scan-time(40000);
}
my $ratio = $large / ($small || 1e-9);
ok $ratio < 32, "scanning 8x the characters costs ~8x, not ~64x (ratio $ratio.fmt('%.2f'))";
