use lib 't/lib';
use Test;
use ModuleMultiUnits;

plan 13;

# A multi of a module, called by its qualified and its imported name: the
# first call and the ones that reuse its winner agree.
constant TAG = 'main';
sub helper { 'main-helper' }
multi sub mine(Int:D $a) { 'main mine' }
multi sub mine(Str:D $a) { 'main mine str' }

my @a = 1, 2;
is (ModuleMultiUnits::kind(1, @a) xx 3).unique.join('|'), 'module int module-helper', 'qualified call';
is (kind(1, @a) xx 3).unique.join('|'), 'module int module-helper', 'imported call';
is (for ^4 { ModuleMultiUnits::kind($_ %% 2 ?? 1 !! 'a', 2) }).join('|'),
    'module int module-helper|module str module-helper|module int module-helper|module str module-helper',
    'alternating argument types';
is (for ^3 { ModuleMultiUnits::chain(1) }).join('|'), 'int > any|int > any|int > any', 'callsame';
is (for ^3 { ModuleMultiUnits::again(1) }).join('|'), 'module from-1|module from-1|module from-1', 'samewith';
is (for ^3 { ModuleMultiUnits::count(1) }).join('|'), '1|2|3', "the module's own lexical";
is ModuleMultiUnits::count('x'), 3, 'and its other candidate sees it';
is (for ^3 { ModuleMultiUnits::line-of(1) }).unique.elems, 1, 'the caller line is stable';

is (for ^3 { (mine(1), call-mine(1)) }).flat.unique.join('|'), 'main mine|module mine',
    'same-named private families of two files stay apart';
is (for ^3 { (call-mine('s'), mine('s')) }).flat.unique.join('|'), 'module mine str|main mine str',
    'in either order';

throws-like { for ^2 { ModuleMultiUnits::kind(1.5, 2) } }, X::Multi::NoMatch, 'no matching candidate';
is (for ^3 { ModuleMultiUnits::own-name(1) }).unique.join('|'), 'own-name', 'the routine keeps its own name';

# A winner the light bind refuses is not remembered under its bare name.
my @*filled = 1, 2;
my sub filled(Str:D $a) { "main $a" }
is (for ^3 { (ModuleMultiUnits::filled(1), ModuleMultiUnits::filled('x'), filled('y')) }).flat.unique.join('|'),
    'filled int 2|filled str 2|main y', 'qualified calls leave the bare name alone';
