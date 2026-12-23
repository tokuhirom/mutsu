use lib 't/lib';
use Test;
use ModuleMultiUnits;
use ImportedProtoFamily;

plan 19;

# An imported family with a proto and several candidates: the first call and
# the ones that reuse its winner agree.
constant TAG = 'main';

is (for ^4 { kind($_ %% 2 ?? 1 !! 'a', 2) }).join('|'),
    'module int module-helper|module str module-helper|module int module-helper|module str module-helper',
    'alternating argument types';
is (for ^3 { chain(1) }).join('|'), 'int > any|int > any|int > any', 'callsame';
is (for ^3 { again(1) }).join('|'), 'module from-1|module from-1|module from-1', 'samewith';
is (for ^3 { own-name(1) }).unique.join('|'), 'own-name', 'the routine keeps its own name';

is (for 1, 200, 1, 200, 'x' { size($_) }).join('|'),
    'module small|module big|module small|module big|module str', 'a where decides per call';
is wheres(), 4, 'and runs once per call';

is (for ^3 { opt(1, :k($_)) }).join('|'), 'int 0|int 1|int 2', 'a named argument';
is (for ^3 { opt('s') }).unique.join('|'), 'str none', 'an omitted one';

my $n = 1;
bump($n, 2) for ^3;
is $n, 7, 'is rw writes the caller variable';
bump($n, 'x') for ^2;
is $n, '7xx', 'through either candidate';

is (for ^3 { around(1) }).unique.join('|'), 'proto(int)', 'a proto body runs';
is (for ^2 { small(5, 1) }).unique.join('|'), 'int', 'a proto constraint that holds';
dies-ok { small(50, 1) }, 'and one that does not';
my $fifty = 50;
dies-ok { for ^2 { small($fifty, 1) } }, 'nor for a variable';
my $rat = 1.5;
throws-like { for ^2 { kind($rat, 2) } }, X::Multi::NoMatch, 'no matching candidate';

is (for 1, 's', 2 { (try dies($_)) // $!.message }).join('|'), 'died on 1|ok s|died on 2',
    'an exception out of a remembered winner';

my @a = 1, 2;
is (for ^3 { sum-of(@a, 1) }).join('|'), '4|5|6', 'an array argument is shared';

is (for ^2 { kind(any(1, 'a'), 2) }).map({ .so }).join('|'), 'True|True', 'a junction argument threads';

{
    my proto sub kind($a, $b) {*}
    my multi sub kind(Int:D $a, $b) { 'inner' }
    is (for ^2 { kind(1, 2) }).unique.join('|'), 'inner', 'a proto of an inner scope hides the import';
}
