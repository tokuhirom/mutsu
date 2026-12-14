use Test;

# Calls made from a frame nested deeper than the env chain's tier limit see
# the same names as shallow calls: outer lexicals, dynamic variables, `$_`,
# and writes made by an earlier call in the same loop.

plan 8;

my $total = 0;
my $*DYN = 'top';
class Node {
    has $.depth;
    has @.kids;
    method sum() { $!depth + [+] @!kids.map(*.sum) }
    method walk(&cb) { cb(self); .walk(&cb) for @!kids }
}
sub build($d) { Node.new(depth => $d, kids => $d < 24 ?? (build($d + 1),) !! ()) }
my $tree = build(0);

sub descend($n, &leaf) {
    if $n == 0 {
        my $seen = 0;
        for ^5 { leaf($_); $seen++ }
        return $seen;
    }
    descend($n - 1, &leaf)
}

my @got;
is descend(30, -> $i { @got.push($i); $total += $i }), 5, 'deep frame loop runs every call';
is @got.join(','), '0,1,2,3,4', 'each call saw its own argument';
is $total, 10, 'writes to an outer lexical from repeated deep calls accumulate';

sub dyn-reader { $*DYN }
sub deep-dyn($n) {
    if $n == 0 {
        my $*DYN = 'inner';
        return (^3).map({ dyn-reader() }).join(',');
    }
    deep-dyn($n - 1)
}
is deep-dyn(25), 'inner,inner,inner', 'dynamic variable declared in a deep frame';

is $tree.sum, [+](0..24), 'method recursion over a deep object tree';
my @depths;
$tree.walk(-> $node { @depths.push($node.depth) });
is @depths.elems, 25, 'callback from deep method frames';

sub deep-topic($n) {
    if $n == 0 { return (^4).map({ $_ * 2 }).join(',') }
    given $n { deep-topic($n - 1) }
}
is deep-topic(20), '0,2,4,6', '$_ in a deep frame is the loop topic';

my $counter = 0;
sub bump { $counter++ }
sub deep-bump($n) { $n == 0 ?? (bump() for ^10) !! deep-bump($n - 1) }
deep-bump(40);
is $counter, 10, 'a named sub called repeatedly from a deep frame updates its outer';
