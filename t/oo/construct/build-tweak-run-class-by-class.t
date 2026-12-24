use Test;

plan 13;

# Rakudo's BUILDALL works class by class, base first: BUILD, the attribute
# initializers and TWEAK of one class, then the next class.
my @l;
class A {
    submethod BUILD { @l.push: 'A.BUILD' }
    submethod TWEAK { @l.push: 'A.TWEAK' }
}
class B is A {
    submethod BUILD { @l.push: 'B.BUILD' }
    submethod TWEAK { @l.push: 'B.TWEAK' }
}
class C is B {
    submethod TWEAK { @l.push: 'C.TWEAK' }
}
sub order(&make) { @l = (); make(); @l.join(' ') }

is order({ B.new }), 'A.BUILD A.TWEAK B.BUILD B.TWEAK', '.new of two classes';
is order({ B.bless }), 'A.BUILD A.TWEAK B.BUILD B.TWEAK', 'bless of two classes';
is order({ C.new }), 'A.BUILD A.TWEAK B.BUILD B.TWEAK C.TWEAK', 'three classes';

class T1 { submethod TWEAK { @l.push: 'T1' } }
class T2 is T1 { submethod BUILD { @l.push: 'T2.BUILD' } }
is order({ T2.new }), 'T1 T2.BUILD', 'the TWEAK of the parent before the only BUILD';

# An initializer of the subclass sees what the parent's TWEAK did.
class P { has $.r is rw = 3; submethod TWEAK { @l.push: 'P.TWEAK'; $!r = 9 } }
class K is P {
    has $.k = do { @l.push: 'k'; self.r + 1 };
    submethod TWEAK { @l.push: "K.TWEAK $!k" }
}
is order({ K.new }), 'P.TWEAK k K.TWEAK 10', 'the initializer runs between the TWEAKs';
is K.new.k, 10, 'the initializer reads the value TWEAK stored';
is K.bless.k, 10, 'the same with bless';
is order({ K.new(:k(1)) }), 'P.TWEAK K.TWEAK 1', 'an argument replaces the initializer';

# A TWEAK of the parent that sets the attribute keeps its initializer away.
class S { submethod TWEAK { self.set } }
class S2 is S { has $.v = do { @l.push: 'v'; 1 }; method set { $!v = 5 } }
is order({ is S2.new.v, 5, 'the value TWEAK stored stays' }), '', 'and the initializer did not run';

# Arguments and failures.
class N1 { submethod BUILD(:$x) { @l.push: "N1.BUILD $x" }; submethod TWEAK(:$x) { @l.push: "N1.TWEAK $x" } }
class N2 is N1 { submethod BUILD(:$x) { @l.push: "N2.BUILD $x" } }
is order({ N2.new(:x(7)) }), 'N1.BUILD 7 N1.TWEAK 7 N2.BUILD 7', 'every submethod gets the arguments';

class F1 { submethod TWEAK { fail 'no' } }
class F2 is F1 { submethod BUILD { @l.push: 'F2.BUILD' } }
my $f;
is order({ $f = F2.new; $f.defined }), '', 'a fail in TWEAK stops before the next class';
isa-ok $f, Failure, 'and .new returns the Failure';
