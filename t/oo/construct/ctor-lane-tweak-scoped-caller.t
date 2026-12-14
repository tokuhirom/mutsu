use Test;

# The constructor lane runs a class's TWEAK/BUILD and its attribute defaults
# under the caller's env as it stands: a method frame's scoped env is no
# longer collapsed into one flat map per construction (#22118). What the
# construction reads, captures and writes must be unchanged.

plan 12;

my $outer-seen = 'outer';

class Node {
    has $.value is required;
    has Node $.next;
    has Int $.depth;
    submethod TWEAK() { $!depth = 1 + ($!next ?? $!next.depth !! 0) }
}

class Tagged {
    has $.tag = $outer-seen;
    has &.cb = -> $x { "$!tag:$x" };
    has @.log;
    submethod BUILD(:$tag) { $!tag = $tag // $outer-seen; @!log.push: 'built' }
}

class Builder {
    has $.prefix = 'p';
    method chain(Int $n) {
        my $mine = 'method-local';
        my Node $node;
        $node = Node.new(value => "$!prefix$_", next => $node) for ^$n;
        ($node, $mine)
    }
    method tagged() {
        my $outer-seen = 'shadowed-in-method';
        Tagged.new
    }
}

my $b = Builder.new;
for ^2 {
    my ($node, $mine) = $b.chain(5);
    is $node.depth, 5, 'TWEAK runs for every node built in a method frame';
    is $mine, 'method-local', 'the method keeps its own lexical across constructions';
}

my $t = $b.tagged;
is $t.tag, 'outer', 'an attribute default reads the class scope, not the calling method';
is $t.cb.(3), 'outer:3', 'a closure in an attribute default captures correctly';
is-deeply $t.log.List, ('built',), 'BUILD ran once';

sub make-many() {
    my @made;
    my $count = 0;
    for ^3 { @made.push: Node.new(value => $_); $count++ }
    (@made.map(*.depth).List, $count)
}
my ($depths, $count) = make-many();
is-deeply $depths, (1, 1, 1), 'constructions inside a sub loop';
is $count, 3, 'the sub\'s own counter is untouched by the constructions';

{
    my $outer-seen = 'block';
    my $t2 = Tagged.new(tag => 'given');
    is $t2.tag, 'given', 'BUILD binds its named argument';
    is $t2.cb.('x'), 'given:x', 'the default closure sees the built tag';
}
is $outer-seen, 'outer', 'no construction wrote the caller\'s lexical';
