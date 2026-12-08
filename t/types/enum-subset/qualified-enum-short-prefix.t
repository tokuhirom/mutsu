use Test;

# A routine of `class Level` in `unit module M` reads `Level::HIGH`: the short
# prefix names the routine's own class, also when the call comes from a unit
# that does not bind `Level` (#20504).

plan 4;

use lib 't/lib';
use QualifiedEnumShortPrefix::Caller;

is Probe.high, 'HIGH', 'an enum member read under the short class name';
is Probe.mid-int, 1, 'and its value';

{
    use QualifiedEnumShortPrefix::Decl;
    is Level::high(), 'HIGH', 'a direct call from a unit that binds Level';
}

dies-ok { EVAL 'Level::NOPE' }, 'an unknown member still fails';
