use Test;

# `cmp` in a comparator block compares numbers numerically, as the
# standalone operator and the default `.sort` order do; and a block that
# runs more than the comparison is called as written
# (Algorithm::NaiveBayes sorts log-probabilities with `$^b.value cmp $^a.value`).

plan 9;

is-deeply (10, 9).sort({ $^a cmp $^b }), (9, 10), '$^a cmp $^b on Ints';
is-deeply (-8.1, -8.9).sort({ $^b cmp $^a }), (-8.1, -8.9), '$^b cmp $^a on negative Rats';
is-deeply (2.5e0, 10e0).sort({ $^a cmp $^b }), (2.5e0, 10e0), 'on Nums';
is-deeply (10, 9).sort(-> $x, $y { $x cmp $y }), (9, 10), 'a pointy comparator';
is-deeply <b a c>.sort({ $^a cmp $^b }), <a b c>, 'Strs still sort by codepoint';

my %h = China => -8.1, Japan => -8.9;
is %h.sort({ $^b.value cmp $^a.value }).map(*.key).join(','), 'China,Japan',
    '.value cmp .value compares the numbers';
is (a => 10, b => 9).sort({ $^a.value cmp $^b.value }).map(*.key).join(','), 'b,a',
    'method-key cmp on Ints';

my @seen;
my @r = (10, 9).sort({ @seen.push: 1; $^a cmp $^b });
is-deeply @r, [9, 10], 'a comparator with more statements sorts';
ok @seen.elems > 0, 'and its other statements run';
