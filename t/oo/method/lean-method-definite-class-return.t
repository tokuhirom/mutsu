use Test;

# A method whose return type is a user class with the `:D` smiley
# (`--> Node:D`) runs in the lean frame; its result is still checked
# against the type on every call (#18267).

plan 9;

class Node {
    has $.v;
    method grow($n --> Node:D) { Node.new(v => $!v + $n) }
    method same(--> Node:D) { self }
    method sub-inst(--> Node:D) { ::('SubNode').new(v => 1) }
    method type-obj($ok --> Node:D) { $ok ?? self !! Node }
    method nil-ret($ok --> Node:D) { $ok ?? self !! Nil }
    method wrong($ok --> Node:D) { $ok ?? self !! 42 }
}
class SubNode is Node { }

my $n = Node.new(v => 1);
my $acc = $n;
$acc = $acc.grow(1) for ^50;
is $acc.v, 51, 'a Node:D result passes on every call';
ok $n.same === $n, 'self passes Node:D';
isa-ok $n.sub-inst, SubNode, 'a subclass instance passes Node:D';

for ^3 { $n.type-obj(True) }
throws-like { $n.type-obj(False) }, X::TypeCheck::Return,
    'a type object fails Node:D after lean calls';
for ^3 { $n.nil-ret(True) }
lives-ok { $n.nil-ret(False) }, 'Nil passes a definite-class return spec';
for ^3 { $n.wrong(True) }
throws-like { $n.wrong(False) }, X::TypeCheck::Return,
    'an Int fails Node:D after lean calls';

class Pt {
    has $.x;
    method moved($d --> Pt:D) { Pt.new(x => $!x + $d) }
}
my $p = Pt.new(x => 0);
$p = $p.moved(2) for ^10;
is $p.x, 20, 'a second class with a :D return';

role R { method r(--> Node:D) { Node.new(v => 9) } }
class WithR does R { }
is WithR.new.r.v, 9, 'a role-composed method with a :D class return';

class Gen {
    method make(--> Gen:D) { self.new }
}
isa-ok Gen.new.make, Gen, 'the declaring class itself as the :D return';
