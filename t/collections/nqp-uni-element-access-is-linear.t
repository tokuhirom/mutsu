use Test;
use nqp;

plan 7;

# `nqp::elems` and `nqp::atpos_i` used to answer from a whole-vector copy of
# the target's elements, so nqp's idiomatic scan --
#
#     while $i < nqp::elems($codes) { ... nqp::atpos_i($codes, $i) ... }
#
# -- paid two O(n) copies per codepoint and ran in O(n^2). `JSON::Fast`'s
# `str-escape` is exactly that loop over `text.NFD`, which made encoding one
# long string quadratic in its length (#8289).

my $codes := 'hello'.NFD;
is nqp::elems($codes), 5, 'nqp::elems answers a Uni codepoint count';
is nqp::atpos_i($codes, 0), 104, 'nqp::atpos_i reads the first codepoint';
is nqp::atpos_i($codes, 4), 111, 'nqp::atpos_i reads the last codepoint';

my $wide := "\c[LATIN SMALL LETTER E WITH ACUTE]x".NFD;
is nqp::elems($wide), 3, 'a decomposed codepoint counts as its NFD elements';
is nqp::atpos_i($wide, 2), 120, 'nqp::atpos_i indexes past a decomposition';

# The scan itself, timed at two sizes. Quadratic would be ~16x for a 4x longer
# input; linear is ~4x. Assert well below the quadratic figure and well above
# the linear one, so only a genuine complexity regression trips it.
#
# Each size is timed several times, interleaved, and the fastest run of each
# is compared. Contention under `prove -j8` only ever adds time to a run (a
# preempted scan is slower, never faster), so the minimum is the estimate of
# the scan's own cost; a median of paired ratios still failed 10/20 times
# under CPU burners because the longer scan is the one more likely to be
# preempted in every pair (#22326). The sizes keep each scan around a
# millisecond or less, shorter than a scheduler slice.
sub scan-time(int $n --> Num) {
    my $codes := ('x' x $n).NFD;
    my $t0 = now;
    my int $i = -1;
    my int $sum = 0;
    nqp::while(
      nqp::islt_i(++$i, nqp::elems($codes)),
      ($sum = nqp::add_i($sum, nqp::atpos_i($codes, $i)))
    );
    (now - $t0).Num;
}

scan-time(1000);   # warm up, so the first timed run pays no one-off cost
my @small;
my @large;
# On a crowded runner fifteen rounds can still leave every long scan preempted
# at least once (seen on CI). More rounds only ever lower each minimum towards
# the scan's own cost, so keep sampling while the ratio looks quadratic: a real
# quadratic scan stays at ~16x however many rounds it gets.
for ^150 -> $round {
    @small.push: scan-time(1000);
    @large.push: scan-time(4000);
    last if $round >= 14 && @small.min > 0 && @large.min / @small.min < 9;
}
my $small = @small.min;
my $large = @large.min;

# Guard against a clock so coarse the ratio is meaningless.
ok $small > 0, 'the short scan took measurable time';
my $ratio = $large / ($small || 1e-9);
ok $ratio < 9, "scanning 4x the codepoints costs ~4x, not ~16x (ratio $ratio.fmt('%.2f'))";
