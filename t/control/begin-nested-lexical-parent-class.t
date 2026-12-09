use Test;

# A lexical class of a block or a routine whose parent is a lexical class of
# the same scope composes at parse time, so a nested BEGIN reaches it and the
# parent it inherits from (ADR-20414, #20166).

plan 7;

my $inherited;
sub inherits { my class B { method x { 'bx' } }; my class K is B { }; BEGIN $inherited = K.x }
is $inherited, 'bx', 'a BEGIN calls a method K inherits from a lexical parent';

sub f { my class B { method x { 'bx' } }; my class K is B { method y { 'ky' } }; K }
is f().x ~ f().y, 'bxky', 'the class keeps its parent and its own methods at run time';
is f().^mro.map(*.^name).join(','), 'K,B,Any,Mu', 'its MRO names the lexical parent';
ok f() === f(), 'every entry of the scope sees the same class';

my class B { method x { 'outer' } }
my $seen;
sub g { my class B { method x { 'inner' } }; my class K is B { }; BEGIN $seen = K.x; K.x }
is $seen, 'inner', 'the parent is the nearest lexical class of its name';
is g(), 'inner', '... at run time too';

my $made;
{ my class P { has $.v = 2 }; my class C is P { method w { $.v * 3 } }; BEGIN $made = C.new.w }
is $made, 6, 'an attribute of the lexical parent initializes at BEGIN time';
