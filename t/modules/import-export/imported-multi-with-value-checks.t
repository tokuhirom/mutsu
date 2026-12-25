use lib $*PROGRAM.parent(3).add('lib');
use Test;
use ValueMulti;

plan 18;

# An imported family one of whose candidates needs a value check (`UInt`,
# `where`) remembers its winners' bodies, which live in the module's unit.
my @k = 1, 2, 3;
for ^3 {
    is basis(2, 1, 0.5), 'pos 2 1 0.5 *', "positional candidate, pass $_";
    is basis(2, 1, 0.5, knots => @k), 'pos 2 1 0.5 3', "with a named array, pass $_";
    is basis(:2degree, :i(4)), 'named 2 4 0 *', "named candidate, pass $_";
}
is ValueMulti::calls(), 6, 'the winner writes its own module variable';

is-deeply (3, 12, 9, 10).map({ grade($_) }).List,
    ('low 3', 'high 12', 'low 9', 'high 10'), 'the value picks the winner';
my &by-block = -> $x { my $u = $x + 1; grade($u) };
is-deeply (8, 9, 8).map(&by-block).List, ('low 9', 'high 10', 'low 9'), 'from a block';

for ^2 { throws-like { basis(-1, 1, 2) }, X::Multi::NoMatch, "a refused value, pass $_" }
is basis(1, 1, 2), 'pos 1 1 2 *', 'and an accepted one afterwards';

my @into;
fill($_, into => @into) for ^3;
is-deeply @into, [0, 1, 2], 'a named array is the caller\'s own';

my @lines = (^2).map: { where-am-i($_) };
is-deeply @lines, [$?LINE - 1, $?LINE - 1], 'callframe names the call';

is (use-it(12), use-it(3), grade(12)).join(' '), 'high 12/pos 12 1 2 * low 3/pos 3 1 2 * high 12',
    'called from the module and from here';
