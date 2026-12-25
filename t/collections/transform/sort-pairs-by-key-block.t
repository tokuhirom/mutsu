use Test;

# `.sort` with a one-argument block over Pairs: the block gets each Pair as a
# positional value, whatever form the block has (#23860).

plan 17;

my @r = (a => 3, b => 1, c => 2);
is @r.sort(-*.value)».key.join, 'acb', 'a WhateverCode';
is @r.sort(*.value)».key.join, 'bca', 'a method call on *';
is @r.sort({ .value })».key.join, 'bca', 'a topic block';
is @r.sort({ $^p.value })».key.join, 'bca', 'a placeholder';
is @r.sort(-> $p { $p.value })».key.join, 'bca', 'a pointy block';
is @r.sort(-> Pair $p { -$p.value })».key.join, 'acb', 'a typed parameter';
is @r.sort({ @_[0].value })».key.join, 'bca', '@_';
sub by-value($p) { $p.value }
is @r.sort(&by-value)».key.join, 'bca', 'a sub';
is %(a => 3, b => 1, c => 2).sort(*.value)».key.join, 'bca', 'the pairs of a hash';
is %(a => 3, b => 1, c => 1).sort({ -.value, .key })».key.join, 'abc', 'a list as the key';
is (5 => 1, 3 => 2, 4 => 0).sort({ .key })».key.join, '345', 'pairs with Int keys';
is (3, a => 1, 2).sort({ $_ ~~ Pair ?? .value !! $_ }).tail, 3, 'pairs among other values';
is (3, a => 1, 2).sort({ $_ ~~ Pair ?? .value !! $_ }).head.key, 'a', 'and the pair comes first';

my $runs = 0;
@r.sort({ $runs++; .value }).sink;
is $runs, 3, 'the block runs once for each pair';
is (try @r.sort({ die 'no key' })) // $!.message, 'no key', 'an error in the block ends the sort';
my $m = 10;
is @r.sort({ $m - .value })».key.join, 'acb', 'a captured variable';
is @r.map({ .key }).join, 'abc', 'the list itself is unchanged';
