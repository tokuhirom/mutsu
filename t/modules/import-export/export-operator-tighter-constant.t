use Test;

# An operator exported with a precedence trait whose argument is a constant
# naming an operator (`is tighter(T)`, `my constant T = &infix:<*>`) keeps
# that precedence in the importing unit, whose parse learns it from the
# export scan of the module's source (#21549). Expected answers are rakudo
# 2026.11's.

plan 3;

use lib 't/lib/ExportTighterConstant';

use ETCUnit;
use ETCPlain;

is 2 * 3 pp 4, 68, 'is tighter(CONSTANT) in a unit module';
is 1 + 2 ll 3, 33, 'is looser(CONSTANT)';
is 2 * 3 qq 4, 68, 'is tighter(CONSTANT) in a module without unit';

