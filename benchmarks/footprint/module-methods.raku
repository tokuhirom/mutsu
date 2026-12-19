# Hot-code footprint workload (ADR-22730 D2): module-style object code.
# Classes with attributes and accessors, a role, named arguments, multi methods,
# private methods and hashes of objects -- the dispatch shapes Anton's
# application benchmarks spend their time in. Deterministic; sized for about
# 0.3G instructions on a release build. Measured by scripts/footprint.py, not
# by the bench series (it is outside benchmarks/*.raku on purpose).

role Weighted {
    has Num $.weight = 1e0;
    method scaled(Numeric $x --> Num) { $x * $!weight }
}

class Node does Weighted {
    has Str $.name is required;
    has Int $.level = 0;
    has %.children;
    has @.tags;

    method add(Node $child, :$tag) {
        %!children{$child.name} = $child;
        @!tags.push($tag) with $tag;
        self
    }
    method depth(--> Int) {
        %!children ?? 1 + %!children.values.map(*.depth).max !! 1
    }
    method !label() { $!name ~ ':' ~ $!level }
    method label() { self!label }

    multi method visit(Int $n) { $n + $!level }
    multi method visit(Str $s) { $s.chars + $!level }
    multi method visit(Node $n) { $n.level - $!level }
}

class Tree {
    has Node $.root;
    has Int $.count = 0;

    method build(Int :$width = 3, Int :$depth = 4) {
        $!root = Node.new(:name<root>, :weight(2e0));
        self!grow($!root, $width, $depth);
        self
    }
    method !grow(Node $parent, Int $width, Int $depth) {
        return unless $depth;
        for ^$width -> $i {
            my $child = Node.new(name => "{$parent.name}.$i", level => $parent.level + 1,
                                 weight => ($i + 1).Num);
            $!count++;
            $parent.add($child, tag => $i %% 2 ?? 'even' !! Nil);
            self!grow($child, $width, $depth - 1);
        }
    }
    method walk(&f) {
        my @queue = $!root;
        while @queue {
            my $n = @queue.shift;
            f($n);
            @queue.append: $n.children.values.sort(*.name);
        }
    }
}

my $sum = 0;
for ^1 {
    my $t = Tree.new.build(:width(4), :depth(5));
    $t.walk(-> $n {
        $sum += $n.visit($n.level);
        $sum += $n.visit($n.name);
        $sum += $n.visit($t.root);
        $sum += $n.scaled($n.level).Int;
        $sum += $n.label.chars;
        $sum += $n.tags.elems;
    });
    $sum += $t.root.depth + $t.count;
}
say $sum;
