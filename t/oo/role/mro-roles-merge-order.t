use v6.e.PREVIEW;
use Test;

# The roles of a class are listed merged as C3 merges parents (#24026).

plan 6;

role A { submethod w { 'A' } }
role B does A { submethod w { 'B' } }
role C does A { submethod w { 'C' } }
role D does B does C { submethod w { 'D' } }
class X does D { submethod w { 'X' } }
class Y is X does A { }
class Z does A does D { }

sub names(@types) { @types.map(*.^name).join(' ') }

is names(X.^mro(:roles)), 'X D B C A Any Mu', 'a role two others do comes after both';
is names(Y.^mro(:roles)), 'Y A X D B C A Any Mu', 'each class has its own roles after it';
is names(Z.^mro(:roles)), 'Z D B C A Any Mu', 'a role done directly and through another is listed once';
is names(X.^mro), 'X Any Mu', 'without :roles there are none';
is X.new.WALK('w', :roles)().join(' '), 'X D B C A', 'WALK goes in the same order';
is names(X.^mro_unhidden(:roles)), 'X D B C A Any Mu', 'also of what is not hidden';
