unit module RelativeLookup;
use Test;

class C {}
class RelativeLookup::D {}

is C.^name, 'RelativeLookup::C', 'short name finds the sibling class';
is RelativeLookup::D.^name, 'RelativeLookup::RelativeLookup::D',
    'qualified name resolves relative to the unit package';
throws-like 'unit module Occupied; class C {}; class Occupied::C {}',
    X::Redeclaration, symbol => 'Occupied::C',
    'a qualified name cannot replace an existing sibling in a unit module';
done-testing;
