# ADR-22739 S0 fixture: the method shapes of a leftist-heap priority queue as Graph's
# shortest-path search runs them (#21074, Grid-graph). Written for this fixture in the
# same shapes: a node class with typed attributes and a TWEAK that reads its children,
# private methods with typed parameters and return types, a destructuring `my`, a
# comparator closure held in a private attribute, and `Type.new(:$named)` construction.
# It measures interpreted method bodies, not one operation; run it 1-2 s on a release build.
#
#   mutsu benchmarks/spec-tier/leftist-heap.raku [N]

class Node {
    has Mu $.value is required;
    has Node $.left;
    has Node $.right;
    has Int $.rank;
    has Int $.elems;

    submethod TWEAK() {
        $!rank  = 1 + ($!right ?? $!right.rank !! 0);
        $!elems = 1
            + ($!left  ?? $!left.elems  !! 0)
            + ($!right ?? $!right.elems !! 0);
    }
}

class Heap {
    has Callable $.comparator = -> Mu $a, Mu $b { $a cmp $b };
    has Callable $!priority-test;
    has Node $.root;

    method !normalize(Mu $a, Mu $b --> Nil) {
        return if $!priority-test.defined;
        my &source = $!comparator;
        $!priority-test = -> Mu $x, Mu $y --> Bool:D { &source($x, $y) === Less };
        Nil
    }

    method !has-priority(Mu $a, Mu $b --> Bool:D) {
        self!normalize($a, $b);
        $!priority-test($a, $b)
    }

    method !make-node(Mu $value, Node $left, Node $right --> Node:D) {
        my $left-rank  = $left  ?? $left.rank  !! 0;
        my $right-rank = $right ?? $right.rank !! 0;
        ($left-rank >= $right-rank)
            ?? Node.new(:$value, :$left, :$right)
            !! Node.new(:$value, left => $right, right => $left)
    }

    method !merge-nodes(Node $first, Node $second --> Node) {
        return $second unless $first;
        return $first  unless $second;
        my ($top, $rest) = self!has-priority($second.value, $first.value)
            ?? ($second, $first)
            !! ($first, $second);
        self!make-node($top.value, $top.left, self!merge-nodes($top.right, $rest))
    }

    method insert(Mu $value --> Heap:D) {
        $!root = self!merge-nodes($!root, Node.new(:$value));
        self
    }

    method pop() {
        return Nil unless $!root;
        my $value = $!root.value;
        $!root = self!merge-nodes($!root.left, $!root.right);
        $value
    }

    method elems() { $!root ?? $!root.elems !! 0 }
}

sub workload(Int $n) {
    my $h = Heap.new(comparator => { $^a.tail <=> $^b.tail });
    # A deterministic scramble of 0..^$n, paired the way the search pairs (vertex, distance).
    my $x = 7;
    for ^$n {
        $x = ($x * 1103515245 + 12345) % 2147483648;
        $h.insert(("v$_", $x % 100003));
    }
    my $sum = 0;
    my $prev = -1;
    my $ordered = True;
    while $h.elems {
        my $p = $h.pop;
        $ordered = False if $p.tail < $prev;
        $prev = $p.tail;
        $sum += $p.tail;
    }
    "sum=$sum ordered=$ordered";
}

my $n = (@*ARGS[0] // 6000).Int;
my $warm = %*ENV<BENCH_DET> ?? 0 !! 2;
workload($n) for ^$warm;
my $t0 = now;
my $result = workload($n);
say "bench-section-seconds: {now - $t0}";
say $result;
