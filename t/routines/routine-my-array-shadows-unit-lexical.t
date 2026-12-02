use Test;

# A routine's own `my @parts` is a new variable: declaring and filling it must
# not write into the module's unit-level `my @parts` of the same name, which
# the module's other routines keep reading (#19865 declaration lane).

plan 4;

use lib $*PROGRAM.parent(2).add('lib-routine-array-shadow');
use RoutineArrayShadow;

is unit-parts(), 3, 'the unit-level array is filled by the module mainline';
is own-parts(), 6, 'the routine sees its own array';
is unit-parts(), 3, 'the unit-level array is untouched by the routine declaring its own';
is unit-rows(), '2,2', 'arrays declared in a module-mainline loop';
