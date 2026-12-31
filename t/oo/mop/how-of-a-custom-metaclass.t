use Test;
use lib $*PROGRAM.parent(3).add('lib');
use SupersedeClassHOW;

# A metaobject of the program's own metaclass knows the type it was made for:
# a metamethod called on it without arguments is asked of that type.
plan 9;

class Bar { method b { 1 } }
is Bar.HOW.^name, 'SupersedingClassHOW', 'the class has the metaclass of the module';
is Bar.HOW.archetypes.^name.split('::').tail, 'Archetypes', 'archetypes, called directly';
nok Bar.HOW.archetypes.nominalizable, 'a flag of it';
ok Bar.HOW.archetypes.nominal, 'another flag';

my $how = Bar.HOW;
nok $how.archetypes.nominalizable, 'through a variable';
nok $how.archetypes(Bar).nominalizable, 'with the type given';

{
    my class Inner { }
    sub flag(Mu \t) { t.HOW.archetypes.nominalizable }
    nok flag(Inner), 'in a routine, for an inner class';
    nok (^3).map({ flag(Inner) }).any, 'and again';
}
{
    my class Foo { }
    my $mixin := Foo.^mixin: role { method r { 2 } };
    nok $mixin.HOW.archetypes.nominalizable, 'a class with a role mixed in';
}
