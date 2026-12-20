use Test;

# ADR-22739: the shapes LeftistHeap (Anton's Grid benchmark) needs in a
# specialized body. Each method runs in sink position past the tier's
# settling count.

plan 9;

class Node {
    has Mu $.value is required;
    has Node $.left;
    has Node $.right;
}
class SubNode is Node {}

class Heap {
    has Node $.root;
    has Int $.n = 0;
    # A method that binds a positional to the caller's container, so the
    # program-wide `is rw` filter is raised.
    method bump($x is rw) { $x++ }
    method !merge(Node $a, Node $b --> Node) {
        return $b unless $a;
        return $a unless $b;
        $a.value <= $b.value
            ?? Node.new(value => $a.value, left => self!merge($a.right, $b), right => $a.left)
            !! Node.new(value => $b.value, left => self!merge($b.right, $a), right => $b.left)
    }
    method insert(Mu $value) {
        $!root = self!merge($!root, Node.new(:$value));
        self
    }
    method pop() {
        my $v = $!root.value;
        $!root = self!merge($!root.left, $!root.right);
        $v
    }
    method set-root($r) { $!root = $r; self }
}

my $h = Heap.new;
for (^400).map({ (7 * $_) % 401 }) { $h.insert($_) }
my @out;
for ^400 { @out.push: $h.pop }
is-deeply @out, [(^400).map({ (7 * $_) % 401 }).sort], 'a heap of type-object and instance arguments';
ok !$h.root.defined, 'the root is the type object again';

my $n = 1;
$h.bump($n);
is $n, 2, 'an is rw method parameter still binds the container';

my $h2 = Heap.new;
for ^300 { $h2.set-root(SubNode.new(value => $_)) }
isa-ok $h2.root, SubNode, 'a subclass instance stored in a class-typed attribute';
is $h2.root.value, 299, 'its value';

class Other { has $.value }
throws-like { $h2.set-root(Other.new(value => 1)) }, X::TypeCheck::Assignment,
    'a wrong object type still dies';
is $h2.root.value, 299, 'and leaves the attribute';

my $h3 = Heap.new;
for ^300 { $h3.insert([~$_, $_ % 7]) }
is $h3.root.value.elems, 2, 'an itemized array argument binds as it is';

my @made = (^300).map({ Node.new(value => $_) });
is @made[299].value, 299, 'constructor calls by class name';
