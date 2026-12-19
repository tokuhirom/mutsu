use Test;

# A TWEAK or BUILD that only reads attributes, calls their generated
# accessors, computes and stores attributes runs without a frame, its stores
# committed together at the end. Every construction below is repeated well
# past the kernel's warm-up, and each must leave exactly the attributes the
# submethod's frame would.

plan 16;

class HeapNode {
    has Mu $.value is required;
    has HeapNode $.left;
    has HeapNode $.right;
    has Int $.rank;
    has Int $.elems;
    has Int $.depth;
    submethod TWEAK() {
        $!rank  = 1 + ($!right ?? $!right.rank !! 0);
        $!elems = 1 + ($!left ?? $!left.elems !! 0) + ($!right ?? $!right.elems !! 0);
        $!depth = 1 + max($!left ?? $!left.depth !! 0, $!right ?? $!right.depth !! 0);
    }
}

sub shape($n) { ($n.rank, $n.elems, $n.depth) }

my $leaf = HeapNode.new(:value(1));
my $node;
for ^200 { $node = HeapNode.new(:value($_), :left($leaf), :right(HeapNode.new(:value(0), :left($leaf)))) }
is-deeply shape($leaf), (1, 1, 1), 'a leaf';
is-deeply shape($node), (2, 4, 3), 'a node over two subtrees';
is-deeply shape($node.right), (1, 2, 2), 'its right subtree';

# A stored attribute read later in the same body sees the store.
class Twice {
    has Int $.a;
    has Int $.b;
    submethod TWEAK() { $!a = 5; $!b = $!a * 2 }
}
my $t;
$t = Twice.new for ^100;
is-deeply ($t.a, $t.b), (5, 10), 'a read after a store sees the store';

# A value the attribute's type refuses: the frame reports it, and nothing
# the body stored before it is left behind.
class Typed {
    has Int $.n;
    has Int $.m;
    has $.v;
    submethod TWEAK() { $!m = 7; $!n = $!v }
}
for ^100 { Typed.new(:v(1)) }
throws-like { Typed.new(:v("x")) }, X::TypeCheck::Assignment, 'a type check fails as on the frame';
is Typed.new(:v(3)).n, 3, 'and the step runs again afterwards';

# A body that bails half-way (a Rat is no kernel value) still runs whole.
class Half {
    has $.x;
    has Int $.a;
    has $.b;
    submethod TWEAK() { $!a = 1; $!b = $!x + 1 }
}
for ^100 { Half.new(:x(1)) }
is-deeply (Half.new(:x(1/2)).a, Half.new(:x(1/2)).b), (1, 3/2), 'a bail mid-body reruns the frame';

# An accessor a subclass overrides is called, not read.
class Big is HeapNode { method rank { 100 } }
my $big = Big.new(:value(9));
is HeapNode.new(:value(1), :right($big)).rank, 101, 'an overridden accessor is called';

# A user `max` reaches the user's routine.
{
    my sub max($a, $b) { 42 }
    class Mine {
        has Int $.d;
        has $.x = 1;
        submethod TWEAK() { $!d = max($!x, 2) }
    }
    my $m;
    $m = Mine.new for ^100;
    is $m.d, 42, 'a lexical max is called';
}

class WithMin {
    has Int $.lo;
    has $.x = 3;
    submethod TWEAK() { $!lo = min($!x, 5) }
}
my $w;
$w = WithMin.new for ^100;
is $w.lo, 3, 'core min';
is WithMin.new(:x(9)).lo, 5, 'core min, other side';

# BUILD steps run the same way.
class Built {
    has Int $.n;
    has Int $.twice;
    submethod BUILD(:$!n = 4) { $!twice = $!n * 2 }
}
my $bb;
$bb = Built.new for ^100;
is $bb.twice, 8, 'a BUILD computing an attribute';
is Built.new(:n(5)).twice, 10, 'with an argument';

# A mixin on the attribute value is no plain object for the truth test.
class Flag {
    has $.inner;
    has Int $.seen;
    submethod TWEAK() { $!seen = $!inner ?? 1 !! 0 }
}
for ^100 { Flag.new(:inner(Flag.new)) }
is Flag.new(:inner(Flag.new but False)).seen, 0, 'a mixed-in Bool is honoured';

# A wrapped routine anywhere sends the step to its frame.
class Wrapped {
    has Int $.r;
    has $.x = 2;
    submethod TWEAK() { $!r = $!x + 1 }
}
my $wr;
$wr = Wrapped.new for ^100;
is $wr.r, 3, 'before a wrap';
sub somewhere($x) { $x }
&somewhere.wrap(-> $x { callsame });
is Wrapped.new.r, 3, 'after a wrap';
