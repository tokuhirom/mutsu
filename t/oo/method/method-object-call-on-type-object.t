use Test;

# A Method object called on a type object runs the call `C.m` runs (#23852):
# the same candidate, the same invocant checks, the same deferral. Every
# answer matches rakudo.

plan 25;

class C {
    has $.a = 3;
    multi method mm($x)     { "any" ~ self.^name ~ self.defined }
    multi method mm(Int $x) { "int" ~ self.^name ~ self.defined }
    multi method dd(C:D: $x) { "D$x" }
    multi method dd(C:U: $x) { "U$x" }
    multi method only-inst(C:D: $x) { "inst$x" }
    method plain($x)    { "C$x" ~ self.^name }
    method inst(C:D: $x) { "inst$x" }
    method type(C:U: $x) { "type$x" }
    method attr($x) { $!a }
    method sum(@v --> Numeric) { @v[0] + @v[1] }
    multi method w($x where * > 2) { "big" }
    multi method w($x) { "small" }
}
class S is C { method plain($x) { "S" ~ callsame } }

# Each call runs three times: the first decides the plan, the others replay it.
sub thrice(&code) { (^3).map({ code() }).unique.join("|") }

my $mm = C.^lookup('mm');
is thrice({ $mm(C, 1) }), 'intCFalse', 'a multi dispatcher on the type object';
is thrice({ $mm(C, "x") }), 'anyCFalse', 'another candidate by argument type';
is thrice({ $mm(C.new, 1) }), 'intCTrue', 'an instance keeps its own answer';
is thrice({ C.$mm(1) }), 'intCFalse', 'the C.$meth form';
my &bound = C.^lookup('mm').assuming(C);
is thrice({ bound(1) }), 'intCFalse', '.assuming the type object';
is thrice({ $mm(S, 1) }), 'intSFalse', "an inherited dispatcher on a subclass's type object";

my $dd = C.^lookup('dd');
is thrice({ $dd(C, 5) }), 'U5', 'a :U candidate is chosen for the type object';
is thrice({ $dd(C.new, 5) }), 'D5', 'and the :D one for an instance';
is thrice({ $dd(S, 5) }), 'U5', "also on a subclass's type object";
is C.C::dd(5), 'U5', 'a qualified call on the type object picks it too';
throws-like { C.^lookup('only-inst')(C, 5) }, X::Multi::NoMatch, 'a multi with only :D candidates';

my $plain = C.^lookup('plain');
is thrice({ $plain(C, 1) }), 'C1C', 'an only method on the type object';
is thrice({ $plain(S, 1) }), 'C1S', "the object's own declaration, not the override";
is thrice({ S.^lookup('plain')(S, 1) }), 'SC1S', 'callsame reaches the parent';

my $inst = C.^lookup('inst');
is $inst(C.new, 1), 'inst1', 'a :D invocant takes an instance';
throws-like { $inst(C, 1) }, X::Parameter::InvalidConcreteness, 'and refuses the type object' for ^2;
my $type = C.^lookup('type');
is thrice({ $type(C, 1) }), 'type1', 'a :U invocant takes the type object';
throws-like { $type(C.new, 1) }, X::Parameter::InvalidConcreteness, 'and refuses an instance';
dies-ok { C.^lookup('attr')(C, 1) }, 'an attribute read on the type object dies' for ^2;
is thrice({ C.^lookup('sum')(C, [1, 2]) }), '3', 'an array argument';
is thrice({ C.^lookup('w')(C, 5) ~ C.^lookup('w')(C, 1) }), 'bigsmall', 'where candidates';

# A qualified call from an override on the type object never comes back to it.
class P { multi method f(Int $x) { "P$x" }; multi method gist(P:D:) { "pg" } }
class Q is P {
    multi method f(Str $x) { "Q" ~ self.P::f($x) }
    multi method gist() { "Q" ~ self.P::gist() }
}
throws-like { Q.f("s") }, X::Multi::NoMatch, "no candidate of the ancestor accepts the call";
is Q.gist, 'Q(Q)', "the built-in answers past the ancestor's :D candidate";
