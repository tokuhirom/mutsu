use Test;

# `.elems` / `.end` on an array or hash that an expression produced (an
# accessor's result, a call's result) rather than a variable.

plan 12;

class Node { has %.children; has @.items }
my $n = Node.new(children => { a => 1, b => 2, c => 3 }, items => [1, 2, 3, 4]);

my $e;
$e = $n.children.elems for ^20;
is $e, 3, 'hash attribute .elems through the accessor';
$e = $n.items.elems for ^20;
is $e, 4, 'array attribute .elems through the accessor';
$e = $n.items.end for ^20;
is $e, 3, 'array attribute .end through the accessor';
$e = $n.children.end for ^20;
is $e, 2, 'hash attribute .end through the accessor';

ok $n.children.elems < $n.items.elems, 'comparison of two accessor counts';

$n.children<d> = 4;
is $n.children.elems, 4, 'the count follows a store';

sub make-hash { my %h = x => 1, y => 2; %h }
is make-hash().elems, 2, '.elems on a sub result';
is (1, 2, 3).Array.elems, 3, '.elems on a method result';

# A user class deriving from Hash/Array keeps its own .elems.
class CountsHash is Hash { method elems { 42 } }
is CountsHash.new.elems, 42, 'a Hash subclass overriding elems';
class CountsArray is Array { method elems { 7 } }
is CountsArray.new.elems, 7, 'an Array subclass overriding elems';

# A lazy array is still refused.
throws-like { (1..*).Array.elems }, X::Cannot::Lazy, 'a lazy array refuses .elems';

# A role mixed into the hash keeps its own .elems.
role Fixed { method elems { 99 } }
is ({ a => 1 } but Fixed).elems, 99, 'a mixin overriding elems';
