unit module CtorLaneFlatten;

# Fixture for t/oo/construct/ctor-lane-flatten-caller-cell.t (#20424).
class Root { }
class Node { has Root $.parent; }

class Maker {
    method run() {
        my $xml = False;
        my @seen;
        for 1..3 {
            # A typed attribute sends `.new` down the constructor lane, which
            # collapses this frame's scoped env into one flat map.
            my $node = Node.new(parent => Root.new);
            @seen.push: $xml;
        }
        @seen
    }
}

our sub make(Bool :$xml! is rw) { Maker.new.run }
