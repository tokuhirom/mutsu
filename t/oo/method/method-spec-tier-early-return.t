use Test;

# Shapes the specializing tier (ADR-22739) compiles in a method that returns
# early: `so`/`not so` of an object or a type object, `return` inside a branch (the jump past
# the other branch is never reached), a typed `my` of a class, `Class.new`
# with no arguments, a statement after the branches that the frame finishes
# (`die` with an interpolated message), a branch block declaring `my`, the
# truth and `.elems` of a Hash, and a user method of no arguments. Each method runs past the
# settle point (called in sink position, as the tier is entered there); the
# results must be those of its frame.

plan 12;

my constant N = 1500;

class Node {
    has $.key;
}

class Pick {
    has $.made = 0;
    method choose(Node $a, Node $b) {
        my Node $fresh = Node.new;
        $!made = $!made + 1;
        if not so $a {
            return $b;
        } elsif not so $b {
            return $a;
        } elsif $a.key eq $b.key {
            return $fresh;
        }
        die "keys differ: {$a.key} vs {$b.key}";
    }
}

my $p = Pick.new;
my $x = Node.new(key => 'x');
my $y = Node.new(key => 'y');
my $none = Node;

$p.choose($none, $x) for ^N;
$p.choose($x, $none) for ^N;
$p.choose($x, Node.new(key => 'x')) for ^N;
my @out;
@out.push: $p.choose($none, $x) for ^N;
is @out.map(*.key).unique.join(','), 'x', 'first branch returns the second argument';
@out = ();
@out.push: $p.choose($x, $none) for ^N;
is @out.map(*.key).unique.join(','), 'x', 'second branch returns the first argument';
@out = ();
@out.push: $p.choose($x, Node.new(key => 'x')) for ^N;
ok @out.all.key.defined.not, 'third branch returns the fresh object';
ok @out.all ~~ Node, 'the fresh object is a Node';
is $p.made, 6 * N, 'every call counted';

my $err;
for ^N {
    try { $p.choose($x, $y); CATCH { default { $err = .message } } }
}
is $err, 'keys differ: x vs y', 'the statement after the branches runs';
is $p.made, 7 * N, 'the failing calls counted too';

class Bag2 {
    has %.items;
    has $.count = 0;
    method size() { %!items.elems }
    method tally($other) {
        if not so $other.items {
            return self;
        } else {
            my $n = $other.items.elems + self.size;
            my $m = $n * 2;
            $!count = $!count + $m;
        }
        self
    }
}

my $b = Bag2.new(items => { a => 1, b => 2 });
my $empty = Bag2.new;
$b.tally($empty) for ^N;
is $b.count, 0, 'an empty Hash is false';
$b.tally($b) for ^N;
is $b.count, 8 * N, 'the block declares `my` and calls a user method';
is $b.size, 2, 'the user method answers';


role Never { method Bool() { False }; method elems() { 0 } }
class Holder {
    has $.h;
    has $.seen = 0;
    method look() {
        if $!h {
            $!seen = $!seen + $!h.elems;
        }
        self
    }
}
my $plain = Holder.new(h => { a => 1, b => 2, c => 3 });
$plain.look for ^N;
is $plain.seen, 3 * N, 'a plain Hash is true and counts its keys';
my $odd = Holder.new(h => { a => 1 } but Never);
$odd.look for ^N;
is $odd.seen, 0, "a role's Bool and elems answer for the Hash";
