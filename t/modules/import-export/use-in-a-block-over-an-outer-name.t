use Test;
use lib 't/lib';

# What a `use` in a block imports is lexical to that block, whatever kind of
# block it is, and nearer there than a routine or constant around it.

plan 24;

sub pk { 62 }
constant K = 11;

given 1 { use BlockImportOverOuter; is pk(), 506, 'given: the import'; is K, 505, 'given: the constant' }
is pk(), 62, 'behind a given';
with 1 { use BlockImportOverOuter; is pk(), 506, 'with'; is K, 505, 'with: the constant' }
is pk(), 62, 'behind a with';
given 1 { when 1 { use BlockImportOverOuter; is pk(), 506, 'when' } }
is pk(), 62, 'behind a when';
given 1 { default { use BlockImportOverOuter; is pk(), 506, 'default' } }
is pk(), 62, 'behind a default';
is K, 11, 'the constant is the outer one again';
given 1 { use BlockImportOverOuter; CATCH { default { is pk(), 506, 'in the CATCH of a given' } }; die 3 }
is pk(), 62, 'behind a given with a CATCH';

sub f { given 1 { use BlockImportOverOuter; pk() } }
is f() + pk(), 568, 'the given a sub ends with';

is (do { use BlockImportOverOuter; pk() }), 506, 'the last call of a do block';
is (do if 1 { use BlockImportOverOuter; pk() }), 506, 'of a do if';
is (do given 1 { use BlockImportOverOuter; pk() }), 506, 'of a do given';
is (do given 1 { when 1 { use BlockImportOverOuter; pk() } }), 506, 'of a do given with a when';
is pk(), 62, 'behind them';

is (1, 2).map({ when 1 { use BlockImportOverOuter; pk() }; default { pk() } }).join(' '), '506 62',
    'a when in a map block';
is (1, 2).map({ (do { use BlockImportOverOuter; pk() }) ~ ' ' ~ pk() }).join(' '), '506 62 506 62',
    'a block in a map block';
my @seen;
(1, 2).map({ { use BlockImportOverOuter; @seen.push: pk() }; @seen.push: pk(); 1 }).eager;
is @seen.join(' '), '506 62 506 62', 'a block that is a statement of a map block';

my $r = do given 1 { sub infix:<+>($a, $b) { 42 }; 1 + 2 };
is $r, 42, 'an operator of a given';
is 1 + 2, 3, 'behind it';
