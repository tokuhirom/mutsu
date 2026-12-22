use Test;

# A specialized method body that calls a method on a list element
# (`@!stack.tail.bounds`: `.tail` answers the element's Scalar), builds a
# Hash literal (`%(min => @!lo, max => @!hi)`) and returns it through a
# `--> Map:D` or `--> List` spec. Each run has to answer what the plain
# frame answers: the element's own method, a fresh Hash each time, and the
# return checks still refusing what they refuse. An inherited body run on
# subclasses of different layouts reads each receiver's own attributes.

plan 18;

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

class Base {
    has $.v = 0;
    method one() { 1 }
    method get() { my $o = self.one; $!v * $o }
}
class Before { has $.pad1 = 'p'; has $.pad2 = 'q' }
class KidA is Base { has $.extra = 100 }
class KidB is Before is Base { has $.other = 200 }
my @kids = Base.new(v => 1), KidA.new(v => 2), KidB.new(v => 3);
my @sums = 0, 0, 0;
for ^600 { for ^3 -> $i { @sums[$i] += @kids[$i].get } }
is @sums[0], 600, 'the declaring class reads its own attribute';
is @sums[1], 1200, 'a subclass instance reads its own';
is @sums[2], 1800, 'so does one with a second parent';

class ListBase {
    has @.a;
    has %.h;
    method one() { 1 }
    method get() { my $o = self.one; %(list => @!a, hash => %!h, o => $o) }
}
class ListKidA is ListBase { has @.pad }
class ListKidB is Before is ListBase { has @!a = 'other'; method mine() { @!a } }
my @lists = ListKidA.new(a => [1], h => {k => 1}), ListKidB.new(a => [2], h => {k => 2});
my @got;
for ^600 { for ^2 -> $i { @got[$i] = @lists[$i].get } }
is-deeply @got.map({ .<list>[0] }).List, (1, 2), 'an @ attribute per receiver, not a same-named private one';
is-deeply @got.map({ .<hash><k> }).List, (1, 2), 'a % attribute per receiver';
