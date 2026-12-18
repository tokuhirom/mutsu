use Test;

# Small method bodies that name a type (return it, construct it) run in a
# lighter frame once warm; the type word keeps meaning the declared type.

plan 7;

class Node { has $.v; has $.w = 0; method kind { 'node' } }
class K {
    method ty($x) { Node }
    method mk($x) { Node.new(v => $x, w => 1) }
    method mk2($v) { Node.new(:$v) }
    method tn($x) { Node.kind ~ $x }
}
my $k = K.new;

is (^4).map({ $k.ty($_).^name }).join(','), 'Node,Node,Node,Node', 'a returned type word';
is (^4).map({ $k.mk($_).v }).join(','), '0,1,2,3', 'Type.new with pairs';
is (^4).map({ $k.mk2($_).v }).join(','), '0,1,2,3', 'Type.new with a named parameter';
is (^3).map({ $k.tn($_) }).join(','), 'node0,node1,node2', 'a method call on a type word';

# A type declared later does not disturb the recorded word.
class Later { }
is (^3).map({ $k.ty($_).^name }).join(','), 'Node,Node,Node', 'after a later class declaration';

# An enum value is a bare word too; it keeps its own answer.
enum Color <Red Green>;
class E { method c($x) { Green } }
my $e = E.new;
is (^3).map({ $e.c($_) }).join(','), 'Green,Green,Green', 'an enum value word';

# augment adds a method the replayed type answers.
use MONKEY-TYPING;
augment class Node { method extra { 'x' } }
is (^3).map({ $k.ty($_).extra }).join(','), 'x,x,x', 'an augmented type word';
