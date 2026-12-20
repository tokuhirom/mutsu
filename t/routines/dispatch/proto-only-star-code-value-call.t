use Test;
use lib 't/lib';
use ProtoOnlyStarCalls;

# A `{*}`-only proto reached through a code value (`&f(...)`, `my &g = &f`)
# or through its package-qualified name dispatches each call to the right
# candidate, call after call with changing argument types, keeps the
# `callsame` chain and `where` clauses, and still rebinds an `is rw` argument.
plan 15;

my &d = &dist;
my @a = 1e0, 2e0;
my @b = 1e0, 4e0;
for ^3 {
    is &d(@a, @b), 4e0, "array candidate through a code value ($_)";
}
is &d(3, 7), 4, 'Int candidate through the same code value';
is &d('abc', 'a'), 'str:2', 'Str candidate through the same code value';
is d(@a, @b), 4e0, 'array candidate again after other types';

is ProtoOnlyStarCalls::dist(5, 1), 4, 'qualified name, Int candidate';
is ProtoOnlyStarCalls::dist(@a, @b), 4e0, 'qualified name, array candidate';

my &k = &kind;
is &k(3), 'int:num', 'callsame walks to the next candidate';
is &k(2.5), 'num', 'a later candidate wins for a Rat';
is &k('x'), 'any', 'the catch-all candidate wins for a Str';

my &p = &pick;
is &p(20), 'big', 'a where clause picks the candidate';
is &p(3), 'small', 'the same code value with a failing where clause';

is &counted(7), 'counted 7', 'a proto with a signature of its own';

my $n = 1;
bump($n);
is $n, 2, 'an is rw proto parameter still writes back';
