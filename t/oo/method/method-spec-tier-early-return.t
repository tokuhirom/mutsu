use Test;

# Shapes the specializing tier (ADR-22739) compiles in a method that returns
# early: `so`/`not so` of an object or a type object, `return` inside a branch (the jump past
# the other branch is never reached), a typed `my` of a class, `Class.new`
# with no arguments, and a statement after the branches that the frame
# finishes (`die` with an interpolated message). Each method runs past the
# settle point (called in sink position, as the tier is entered there); the
# results must be those of its frame.

plan 7;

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
