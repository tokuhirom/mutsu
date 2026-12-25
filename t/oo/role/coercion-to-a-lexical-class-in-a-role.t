use v6;
use Test;

# A method of a role coerces its parameter to a lexical class of the role's
# body or of the module around it (#23923).

plan 3;

role R {
    my class SD { has $.x; method COERCE(%v) { self.new: x => %v<x> } }
    method f(SD() $a) { $a.x }
    method g(SD(Hash) $a, SD() $b) { $a.x + $b.x }
}
class Z does R { }
is Z.f({ x => 3 }), 3, 'declared in the role';
is Z.g({ x => 1 }, { x => 2 }), 3, 'with a source type';

module M {
    my class SD { has $.x; method COERCE($v) { self.new: x => $v } }
    role Q is export { method f(SD() $a) { $a.x } }
}
import M;
class Y does Q { }
is Y.f(3), 3, 'declared around the role';
