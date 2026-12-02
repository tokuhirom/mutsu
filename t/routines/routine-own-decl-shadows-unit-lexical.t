use Test;

# #19887: a routine's own `my @x` / `my %x` declaration is its binding, not
# the module's unit-level variable of the same name. A declaration the general
# store or the array declaration lane takes (typed, `is default`, shaped, with
# a Nil element, a hash) used to write the unit's variable, so the module's
# other routines read the routine's value. An assignment to the unit variable
# from a routine without its own still writes it, and an `our` declaration
# still writes the package variable.

use lib 't/lib-routine-own-decl';
use ShadowDecl;

plan 12;

is typed-array(), 4, 'a typed my @x in a routine';
is unit-parts(), 2, '... leaves the unit @x alone';
is typed-hash(), 2, 'a typed my %x in a routine';
is unit-hash(), 1, '... leaves the unit %x alone';
is default-array(), 3, 'my @x is default(...) = ...';
is unit-parts(), 2, '... leaves the unit @x alone';
is shaped-array(), 3, 'a shaped my @x[3]';
is nil-list(), 3, 'a my @x with a Nil element';
is unit-parts(), 2, '... both leave the unit @x alone';
is our-decl(), 3, 'an our @x declaration in a routine';
is our-read(), 3, '... still writes the package variable';
is (unit-write(), unit-parts()).join(','), '3,3',
    'an assignment from a routine without its own @x still writes the unit @x';
