use v6.e.PREVIEW;
use Test;

# In 6.e, too, the `multi` BUILD/TWEAK candidates of a class's roles are one
# dispatch; an `only` submethod of a role runs beside the class's.

plan 6;

my @ran;
sub ran(&code) { @ran = (); code(); @ran.join(' ') }

role R { multi submethod TWEAK { @ran.push: 'R' }; multi submethod other { 'other' } }
class C does R { }
is ran({ C.new }), 'R', 'a `multi submethod TWEAK` runs once';
is C.other, 'other', 'a role\'s `multi submethod` can be called on the class';
role M does R { multi submethod TWEAK(:$m) { @ran.push: 'M'; callsame } }
class N does M { }
is ran({ N.new }), 'M', 'a role takes no `multi submethod` from the role it does';

role X { multi submethod TWEAK(:$x) { @ran.push: 'X' } }
class D does X { multi submethod TWEAK(:$y) { @ran.push: 'D'; callsame } }
is ran({ D.new }), 'D X', 'the class\'s own goes on to the role\'s';

role O { submethod TWEAK { @ran.push: 'O' } }
class E does O { submethod TWEAK { @ran.push: 'E' } }
is ran({ E.new }), 'O E', '`only` submethods both run';
class F does O { multi submethod TWEAK { @ran.push: 'F' } }
is ran({ F.new }), 'O F', '... also beside a `multi` of the class';
