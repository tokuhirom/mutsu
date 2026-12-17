use Test;

# An exception a `use` raises while its module loads or imports (the module's
# mainline dies, its `sub EXPORT` dies) is a compile-time error of the unit:
# it does `X::Comp`, as rakudo's `X::AdHoc+{X::Comp}` does, and a `CATCH`
# around the `EVAL` sees it only that way (#22484).

plan 7;

use lib 't/lib/use-x-comp';
use UseXCompExport;

try EVAL 'use UseXCompExport <Nope>;';
ok $! ~~ X::Comp, 'a dying `sub EXPORT` raises an X::Comp';
is $!.message, 'not exported: Nope', 'its message is the die message';

throws-like { EVAL 'use UseXCompExport <Nope>;' }, X::Comp,
    'throws-like sees the X::Comp';

my $caught;
{
    EVAL 'use UseXCompExport <Nope>;';
    CATCH { default { $caught = $_ } }
}
ok $caught ~~ X::Comp, 'a CATCH around the EVAL gets the X::Comp';

try EVAL 'use UseXCompMainline;';
ok $! ~~ X::Comp, "a module whose mainline dies raises an X::Comp";
is $!.message, 'mainline dies', 'its message is the die message';

try EVAL q[BEGIN die "boom"];
isa-ok $!, X::Comp::BeginTime, 'a BEGIN die stays X::Comp::BeginTime';
