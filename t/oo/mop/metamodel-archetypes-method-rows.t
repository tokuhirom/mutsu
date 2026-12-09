use Test;

# ADR-11276 §9.228: `Metamodel::Archetypes`' constructor and flag methods
# are rows of the method table. As in rakudo's NQP class, every flag is a
# native int: `1` when set by a true named argument, `0` otherwise.

plan 16;

my $a = Metamodel::Archetypes.new(:nominal, :inheritalizable);
is $a.^name, 'Perl6::Metamodel::Archetypes', 'the class rakudo reports';
is $a.nominal, 1, 'a set flag reads 1';
is $a.nominal.^name, 'Int', 'as an Int';
is $a.generic, 0, 'an unset flag reads 0';
is $a.augmentable, 0, 'augmentable is a flag too';
is $a.inheritalizable, 1, 'inheritalizable is set';

is $a.nominalish, 1, 'nominalish: nominal';
is $a.inheritablish, 1, 'inheritablish: inheritalizable';
is $a.composablish, 0, 'composablish: neither flag';
is Metamodel::Archetypes.new(:composalizable).composablish, 1, 'composablish: composalizable';

is Metamodel::Archetypes.new(:nominal(0)).nominal, 0, 'a false argument leaves the flag unset';
is Metamodel::Archetypes.new(:nominal(5)).nominal, 1, 'a true argument sets it to 1';
is Metamodel::Archetypes.new(:nominal, :foo).nominal, 1, 'an unknown named argument is ignored';
is Metamodel::Archetypes.new(:parametric).parametric, 1, 'parametric is a flag too';

is Int.HOW.archetypes.nominal, 1, "a class's archetypes are nominal";
is Int:D.HOW.archetypes.definite, 1, "a definite type's archetypes are definite";
