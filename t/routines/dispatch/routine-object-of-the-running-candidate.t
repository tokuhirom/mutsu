use v6;
use Test;

# `&?ROUTINE` is the routine whose body runs: in a candidate of a `multi` that
# candidate, not the dispatcher (#23890).

plan 21;

multi sub f(Int $x) { &?ROUTINE.signature.raku }
multi sub f(Str $x) { &?ROUTINE.multi }
is f(1), ':(Int $x)', 'a multi sub sees its candidate';
ok f('a'), 'which is a multi candidate';

multi sub down(Int $x) { $x > 2 ?? $x !! &?ROUTINE($x + 1) }
multi sub down(Str $x) { 's' }
is down(1), 3, 'calling it recurses into the candidate';

multi sub narrow(Int $x) { try &?ROUTINE('a'); $!.defined }
multi sub narrow(Str $x) { 's' }
ok narrow(1), 'and does not dispatch to a sibling';

my @seen;
proto sub g(|) { @seen.push(&?ROUTINE.signature.raku); {*} }
multi sub g(Int $x) { @seen.push(&?ROUTINE.signature.raku) }
g(1);
is @seen.join(' '), ':(|) :(Int $x)', 'the proto body sees the proto';

class C {
    multi method m(Int $x) { &?ROUTINE.signature.raku }
    multi method m(Str $x) { &?ROUTINE.multi }
    method only($x) { &?ROUTINE.signature.raku }
    method !hidden($x) { &?ROUTINE.signature.raku }
    method call-hidden { self!hidden(1) }
    method !again($x) { $x > 2 ?? $x !! &?ROUTINE(self, $x + 1) }
    method call-again { self!again(1) }
    submethod sub($x) { &?ROUTINE.WHAT }
    method CALL-ME($x) { &?ROUTINE.signature.raku }
    multi method in-block(Int $x) { (1,).map({ &?ROUTINE.signature.raku })[0] }
    multi method in-block(Str $x) { }
}
is C.m(1), ':(C $:: Int $x, *%_)', 'a multi method sees its candidate';
ok C.m('a'), 'which is a multi candidate';
is C.only(1), ':(C $:: $x, *%_)', 'an only method';
is C.call-hidden, ':(C $:: $x, *%_)', 'a private method';
is C.call-again, 3, 'a private method calls itself through it';
is C.new.sub(1), Submethod, 'a submethod';
is C.new.(1), ':(C $:: $x, *%_)', 'CALL-ME';
is C.in-block(1), ':(C $:: Int $x, *%_)', 'in a block of the method';

class P {
    proto method f(|) { @seen = &?ROUTINE.is_dispatcher; {*} }
    multi method f(Int $x) { @seen.push(&?ROUTINE.is_dispatcher) }
}
P.f(1);
ok @seen[0], 'a proto method sees the dispatcher';
nok @seen[1], 'and its candidate itself';

class Base { multi method m(Int $x) { &?ROUTINE.signature.raku } }
class Derived is Base { multi method m(Str $x) { &?ROUTINE.signature.raku } }
is Derived.m(1), ':(Base $:: Int $x, *%_)', 'an inherited candidate';
is Derived.m('a'), ':(Derived $:: Str $x, *%_)', 'and one of the class itself';

class Redispatch {
    multi method m(Int $x) { "int $x" }
    multi method m(Str $x) { &?ROUTINE.dispatcher.(self, 3) }
    method only { &?ROUTINE.dispatcher }
}
is Redispatch.m('a'), 'int 3', 'the dispatcher of the running candidate can be called';
my $m = Redispatch.^lookup('m');
ok $m.candidates[0].dispatcher === $m, 'it is the method the class has';
nok $m.dispatcher.defined, 'which has none itself';
nok Redispatch.only.defined, 'nor has an only method';
