use Test;

# A specialized method body that calls a method on a list element
# (`@!stack.tail.bounds`: `.tail` answers the element's Scalar), builds a
# Hash literal (`%(min => @!lo, max => @!hi)`) and returns it through a
# `--> Map:D` or `--> List` spec. Each run has to answer what the plain
# frame answers: the element's own method, a fresh Hash each time, and the
# return checks still refusing what they refuse.

plan 13;

class Leaf {
    has @.lo = 0e0;
    has @.hi = 1e0;
    method bounds(:$context = Nil --> Map:D) {
        return $context ?? $context.bounds() !! %(min => @!lo, max => @!hi)
    }
    method pair-list(--> List) { (@!lo[0], @!hi[0]) }
}

class Stack is Leaf {
    has Leaf @.stack;
    method bounds(--> Map:D) {
        return @!stack.elems
            ?? @!stack.tail.bounds
            !! %(min => [-1e0], max => [-2e0])
    }
    method tail-pairs(--> List) { @!stack.tail.pair-list }
}

my $s = Stack.new(stack => [Leaf.new(lo => [5e0], hi => [6e0])]);
my $b;
$b = $s.bounds for ^1000;
isa-ok $b, Hash, 'the tail element answers a Hash';
is $b<min>[0], 5e0, 'from the element itself';
is $b<max>[0], 6e0, 'both keys';
ok $s.bounds !=== $s.bounds, 'a fresh Hash each call';
$b<min> = 'changed';
is $s.bounds<min>[0], 5e0, 'changing a result leaves the next one alone';

my $p;
$p = $s.tail-pairs for ^1000;
is-deeply $p, (5e0, 6e0), '--> List of a List';

my $e = Stack.new;
my $eb;
$eb = $e.bounds for ^1000;
is $eb<min>[0], -1e0, 'the empty stack takes the other branch';

my $two = Stack.new(stack => [Leaf.new, Leaf.new(lo => [7e0], hi => [8e0])]);
is $two.bounds<min>[0], 7e0, 'the last element of a longer stack';

$s.stack.push(Leaf.new(lo => [9e0], hi => [10e0]));
is $s.bounds<min>[0], 9e0, 'a pushed element is the new tail';

class Bad {
    has $.mode = 0;
    method one() { 1 }
    method get(--> Map:D) { my $o = self.one; $!mode ?? Map !! %(a => $o) }
}
my $bad = Bad.new;
my $g;
$g = $bad.get for ^1000;
is $g<a>, 1, 'a Hash passes --> Map:D';
my $bad-u = Bad.new(mode => 1);
throws-like { $bad-u.get }, X::TypeCheck::Return, 'a Map type object still fails --> Map:D';

class Lister {
    method one() { 1 }
    method get($want --> List) { my $o = self.one; $want ?? [$o, 2] !! %(a => $o) }
}
my $l = Lister.new;
my $lv;
$lv = $l.get(True) for ^1000;
is-deeply $lv, [1, 2], 'an Array passes --> List';
throws-like { $l.get(False) }, X::TypeCheck::Return, 'a Hash still fails --> List';
