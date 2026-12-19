use Test;

# Compiled bodies of the specializing tier (ADR-22739 S3) that construct
# objects with `Class.new(k => v, ...)`, and positional parameters that hold
# lists. Each method runs past the settle point (called in sink position, as
# the tier is entered there); the results must be those of its frame.

plan 8;

my constant N = 1500;

class Leaf {
    has Mu $.value;
    has Int $.w;
}
class Node {
    has Mu $.value;
    has $.rank;
    submethod TWEAK() { $!rank = $!value ~~ Positional ?? $!value.elems !! 1 }
}

class Maker {
    has Int $.made = 0;
    has $.last;
    has Int $.sum = 0;
    method count(*@x) { @x.elems }
    method leaf(Mu $v, Int $w) { $!made = $!made + 1; $!last = Leaf.new(value => $v, :$w) }
    method node(Mu $v) { $!last = Node.new(value => $v) }
    method pass(Mu $v) { $!sum = $!sum + self.count($v) }
}

my $m = Maker.new;
my ($ws, $vs) = 0, 0;
for ^N { $m.leaf(('a', $_), $_); $ws += $m.last.w; $vs += $m.last.value.tail }
is $ws, (^N).sum, 'a construction with no TWEAK';
is $vs, (^N).sum, 'a list value stored by the construction';
is $m.made, N, 'the store before the construction';

my $r = 0;
for ^N { $m.node(('a', 'b', $_)); $r += $m.last.rank }
is $r, 3 * N, 'a construction that runs TWEAK';
$m.node(7);
is $m.last.rank, 1, 'TWEAK on another value';

for ^N { $m.pass(('a', $_)) }
is $m.sum, N, 'a list parameter stays one item through a call';

class Dies {
    has $.v;
    submethod TWEAK() { die "tweak-died" if $!v == -1 }
}
class Maker2 {
    has $.last;
    method make($v) { $!last = Dies.new(v => $v) }
}
my $m2 = Maker2.new;
$m2.make($_) for ^N;
throws-like { $m2.make(-1) }, X::AdHoc, message => 'tweak-died', 'a dying TWEAK';
$m2.make(5);
is $m2.last.v, 5, 'a construction after the failure';
