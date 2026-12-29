use Test;

# A constructor that hands on to `Mu`'s: `callwith`, `nextwith`, `callsame`
# and `self.Mu::new` build an object of the receiver's class, run its BUILD and
# TWEAK, and honour what the class or a subclass overrides. Each form runs
# several times: a later call may take a shorter way than the first.
plan 51;

sub thrice(&code) { (^3).map({ code() }).List }

class CW { has $.a; has $.b = 7; method new($a) { callwith(:$a) } }
is-deeply thrice({ my $o = CW.new(3); ($o.^name, $o.a, $o.b) }), (('CW', 3, 7) xx 3).List, 'callwith';

class NW { has $.a; method new($a) { nextwith(a => $a * 2) } }
is-deeply thrice({ NW.new(3).a }), (6, 6, 6), 'nextwith';

class CS { has $.a; method new(*%h) { callsame } }
is-deeply thrice({ CS.new(a => 5).a }), (5, 5, 5), 'callsame';

class MN { has $.a; has $.b = 7; method new($a) { self.Mu::new(:$a) } }
is-deeply thrice({ my $o = MN.new(3); ($o.^name, $o.a, $o.b) }), (('MN', 3, 7) xx 3).List, 'self.Mu::new';

class MS { has $.a; has $.b; method new(*%h) { self.Mu::new(|%h, b => 1) } }
is-deeply thrice({ my $o = MS.new(a => 5); ($o.a, $o.b) }), ((5, 1) xx 3).List, 'self.Mu::new with a spread';

class ME { has $.a = 4; method new($x) { self.Mu::new } }
is-deeply thrice({ ME.new(1).a }), (4, 4, 4), 'self.Mu::new without arguments';

# A subclass of a class with such a constructor.
class CW2 is CW { has $.c = 9 }
class MN2 is MN { has $.c = 9 }
is-deeply thrice({ my $o = CW2.new(3); ($o.^name, $o.a, $o.c) }), (('CW2', 3, 9) xx 3).List, 'callwith in a parent';
is-deeply thrice({ my $o = MN2.new(3); ($o.^name, $o.a, $o.c) }), (('MN2', 3, 9) xx 3).List, 'self.Mu::new in a parent';

# BUILD and TWEAK.
my @log;
class BT {
    has $.a; has $.t;
    submethod BUILD(:$a) { @log.push("BUILD $a"); $!a = $a + 1 }
    submethod TWEAK(:$a) { @log.push("TWEAK $a"); $!t = $!a * 10 }
}
class BTC is BT { method new($a) { callwith(:$a) } }
class BTM is BT { method new($a) { self.Mu::new(:$a) } }
for BTC, BTM -> $class {
    @log = ();
    is-deeply thrice({ my $o = $class.new(1); ($o.a, $o.t) }), ((2, 20) xx 3).List, "$class.^name(): BUILD and TWEAK ran";
    is-deeply @log.join(','), ('BUILD 1,TWEAK 1' xx 3).join(','), "$class.^name(): once per object";
}

# A `bless` of the class's own is the one that runs.
class OB { has $.a; method bless(*%h) { @log.push('own'); callsame } }
class OBC is OB { method new($a) { callwith(:$a) } }
class OBM is OB { method new($a) { self.Mu::new(:$a) } }
for OBC, OBM -> $class {
    @log = ();
    is-deeply thrice({ $class.new(1).a }), (1, 1, 1), "$class.^name(): the object";
    is @log.elems, 3, "$class.^name(): own bless";
}

# A `bless` added later is seen.
class LateC { has $.a; method new($a) { callwith(:$a) } }
class LateM { has $.a; method new($a) { self.Mu::new(:$a) } }
for LateC, LateM -> $class {
    is-deeply thrice({ $class.new(1).a }), (1, 1, 1), "$class.^name(): before";
    @log = ();
    $class.^add_method('bless', my method (*%h) { @log.push('late'); self.Mu::bless(|%h) });
    $class.^compose;
    is $class.new(2).a, 2, "$class.^name(): after";
    is @log.elems, 1, "$class.^name(): the added bless ran";
}

# Positionals are refused, required attributes are required.
class PosC { method new($a) { callwith($a) } }
class PosM { method new($a) { self.Mu::new($a) } }
class ReqC { has $.a is required; method new($x) { callwith(b => $x) } }
class ReqM { has $.a is required; method new($x) { self.Mu::new(b => $x) } }
class TypC { has Int $.a; method new($a) { callwith(:$a) } }
class TypM { has Int $.a; method new($a) { self.Mu::new(:$a) } }
for ^2 {
    dies-ok { PosC.new(1) }, 'callwith: a positional is refused';
    dies-ok { PosM.new(1) }, 'self.Mu::new: a positional is refused';
    throws-like { ReqC.new(1) }, X::Attribute::Required, 'callwith: a required attribute';
    throws-like { ReqM.new(1) }, X::Attribute::Required, 'self.Mu::new: a required attribute';
    throws-like { TypC.new('x') }, X::TypeCheck, 'callwith: a type check';
    throws-like { TypM.new('x') }, X::TypeCheck, 'self.Mu::new: a type check';
}

# A Junction is a value of `*%attrinit`.
class JunC { has $.a; method new(Mu $a) { callwith(:$a) } }
class JunM { has $.a; method new(Mu $a) { self.Mu::new(:$a) } }
is-deeply thrice({ JunC.new(1|2).a.^name }), ('Junction' xx 3).List, 'callwith: a Junction';
is-deeply thrice({ JunM.new(1|2).a.^name }), ('Junction' xx 3).List, 'self.Mu::new: a Junction';

# The attribute has a container of its own.
class RwC { has $.a is rw; method new($a is rw) { callwith(:$a) } }
class RwM { has $.a is rw; method new($a is rw) { self.Mu::new(:$a) } }
for RwC, RwM -> $class {
    my $v = 1;
    my @o = (^3).map({ $class.new($v) });
    $v = 2; @o[0].a = 5;
    is-deeply (@o.map(*.a).List, $v), ((5, 1, 1), 2), "$class.^name(): a copy of the variable";
}

# On an exception class.
class XC is Exception { has $.a; method new($a) { callwith(:$a) }; method message { "a is $!a" } }
class XM is Exception { has $.a; method new($a) { self.Mu::new(:$a) }; method message { "a is $!a" } }
is-deeply thrice({ XC.new(1).message }), ('a is 1' xx 3).List, 'callwith in an exception class';
is-deeply thrice({ try XM.new(1).throw; $!.message }), ('a is 1' xx 3).List, 'self.Mu::new in an exception class';

# On an object: the class of the object is what is built.
class Obj { has $.a; method again($a) { self.Mu::new(:$a) } }
is-deeply thrice({ my $o = Obj.new(a => 1).again(2); ($o.^name, $o.a) }), (('Obj', 2) xx 3).List, 'self.Mu::new on an object';
is-deeply thrice({ Obj.new(a => 1).Mu::new(a => 3).a }), (3, 3, 3), '.Mu::new on an object';
is-deeply thrice({ Obj.new(a => 1).Mu::new.a }), (Any, Any, Any), '.Mu::new on an object without arguments';
is-deeply thrice({ Obj.new(a => 1).Mu::clone(a => 3).a }), (3, 3, 3), '.Mu::clone';
class Rol does Positional { has $.a; method new($a) { callwith(:$a) } }
is-deeply thrice({ Rol.new(1).a }), (1, 1, 1), 'a class with a role';

# A hash default of a single pair: each object has its own hash.
class P1 { has %.h = a => 1 }
class P2 { has %.h = 'a' => 1 }
class P3 { has %.h = (a => 1) }
class P4 { has %.h = :a(1) }
class P5 { has %.h = :a }
class P6 { has %.h = :a, :!b }
for P1, P2, P3, P4, P5, P6 -> $class {
    my @o = (^3).map({ $class.new });
    @o[0].h<a> = 9; @o[1].h<z> = 8;
    my %want = $class.new.h;
    is-deeply (@o[0].h<a>, @o[1].h<z>, @o[2].h.raku), (9, 8, %want.raku), "$class.^name(): own hash";
}
