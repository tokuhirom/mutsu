use lib 't/lib-use-sub-arg';
use Test;

# A routine of the unit exists when the parser has read its declaration
# (ADR-19959 slice 1): a later `use M &handler` hands that routine to the
# module's `sub EXPORT`, which may call it while the unit is still being
# parsed, and the routine the unit calls at run time is the same object.
# Checked against rakudo (RakuAST frontend).

plan 3;

sub handler($n) { $n + 1 }

use KeepsHandler &handler;

is value-at-export(), 21, 'sub EXPORT called the routine while the unit was parsed';
ok kept-handler() === &handler, 'the routine sub EXPORT kept is the one the unit installed';
is kept-handler()(1), 2, 'and it runs';
