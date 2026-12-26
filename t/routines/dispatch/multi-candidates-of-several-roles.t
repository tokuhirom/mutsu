use Test;

# The `multi` candidates that a class takes from its roles are one dispatch.
# Equally narrow ones are tried nearest first: the class's own, then those of
# the role composed last, each role before the ones it does itself.

plan 19;

my @ran;
sub ran(&code) { @ran = (); code(); @ran.join(' ') }

role Base  { multi submethod TWEAK { @ran.push: 'Base' } }
role Near does Base { multi submethod TWEAK { @ran.push: 'Near' } }
class Hides does Near { }
is ran({ Hides.new }), 'Near', 'the nearer of two TWEAKs with one signature runs alone';

role Args does Base { multi submethod TWEAK(:$x) { @ran.push: 'Args'; callsame } }
class Continues does Args { }
is ran({ Continues.new }), 'Args Base', 'callsame goes on to the other role';

role NeedsX { multi submethod BUILD(:$x!) { @ran.push: 'X' } }
role NeedsY does NeedsX { multi submethod BUILD(:$y!) { @ran.push: 'Y' } }
class Picks does NeedsY { }
is ran({ Picks.new(:x) }), 'X', 'the arguments choose the BUILD of the farther role';
is ran({ Picks.new(:y) }), 'Y', '... or of the nearer';
throws-like { Picks.new }, X::Multi::NoMatch, 'none matches';

class Child is Picks { }
is ran({ Child.new(:y) }), 'Y', 'an inherited one runs once';

class Own does Args { multi submethod TWEAK(:$z!) { @ran.push: 'Own'; callsame } }
is ran({ Own.new(:z) }), 'Own Args Base', 'the class\'s own comes first';
is ran({ Own.new }), 'Args Base', '... unless it does not match';

role Param[$t] { multi submethod TWEAK(:$a) { @ran.push: "Param$t" } }
class Typed does Param[3] { }
is ran({ Typed.new }), 'Param3', 'the argument of a parametric role';

role Scoped { my $z = 5; method five { $z }; multi submethod TWEAK { @ran.push: $z + self.five } }
class ScopedUser does Scoped { }
is ran({ ScopedUser.new }), '10', 'the role body\'s own variable';

role Fails { submethod BUILD { fail 'no' } }
class FailsUser does Fails { }
my $failure = FailsUser.new;
isa-ok $failure, Failure, 'a `fail` in a role\'s BUILD is what `new` returns';
$failure.so;

role A { multi method m(:$a) { @ran.push: 'A'; callsame } }
role B { multi method m(:$b) { @ran.push: 'B'; callsame } }
role D does A does B { multi method m(:$d) { @ran.push: 'D'; callsame } }
role E does A { multi method m(:$e) { @ran.push: 'E'; callsame } }
class AB does A does B { }
is ran({ AB.m }), 'B A', 'the role composed last is first';
class Three does D does E { multi method m(:$c) { @ran.push: 'C'; callsame } }
is ran({ Three.m }), 'C E A D B', 'own, then depth first; a role reached twice counts once';
class OnlyD does D { }
is ran({ OnlyD.m }), 'D A B', 'a role before the ones it does';
is ran({ D.new.m }), 'D A B', 'the pun of a role';
class Late { also does A; multi method m(:$c) { @ran.push: 'C'; callsame }; also does B }
is ran({ Late.m }), 'C B A', '`also does`';

role Order does A {
    multi method m(:$o1) { @ran.push: '1'; callsame }
    multi method m(:$o2) { @ran.push: '2'; callsame }
}
class Ordered does Order { }
is ran({ Ordered.m }), '1 2 A', 'candidates of one role keep their order';

role Narrow { multi method n(Int) { 'Int' } }
role Wide { multi method n(Any) { 'Any' } }
class Ranked does Narrow does Wide { }
is Ranked.n(1), 'Int', 'a narrower candidate wins wherever it comes from';
is Ranked.n('a'), 'Any', '... and the wide one takes the rest';
