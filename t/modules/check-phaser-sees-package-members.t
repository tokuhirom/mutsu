use Test;

# A CHECK phaser runs when the unit is compiled: what its packages declare
# exists by then (#23893).

plan 6;

my @seen;
module K {
    class A { }
    enum E <a b>;
    our sub f { 4 }
    constant c = 9;
    our $x = 3;
}
class Outer { class Inner { } }
CHECK @seen.push: K::A.^name, K::E::b.value, K::f(), K::c, K::<$x>.defined, Outer::Inner.^name;

is @seen[0], 'K::A', 'a class of a module';
is @seen[1], 1, 'an enum value of a module';
is @seen[2], 4, 'an our sub of a module';
is @seen[3], 9, 'a constant of a module';
nok @seen[4], 'an our variable is not assigned yet';
is @seen[5], 'Outer::Inner', 'a class in a class';
