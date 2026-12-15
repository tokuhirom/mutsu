use Test;

plan 7;

# `$!attr.method` reads the attribute's current value on each call.
class Node {
    has Node $.left;
    has Node $.right;
    has Int $.rank;
    submethod TWEAK() {
        $!rank = 1 + ($!right ?? $!right.rank !! 0) + ($!left ?? $!left.rank !! 0);
    }
}
my $leaf = Node.new;
is $leaf.rank, 1, 'leaf rank';
my $n = Node.new(left => $leaf, right => Node.new(right => $leaf));
is $n.rank, 4, 'rank sums the subtrees through $!x.rank';

class Holder {
    has $!thing;
    has %!h;
    method set($t) { $!thing = $t }
    method thing-len() { $!thing.chars }
    method swap-and-len() { self.set('abcdef'); $!thing.chars }
    method add(*%kv) { %!h.append(%kv); %!h.elems }
}
my $h = Holder.new;
$h.set('abc');
is $h.thing-len, 3, 'method call on a private scalar attribute';
$h.set('hello');
is $h.thing-len, 5, 'sees the reassigned attribute';
is $h.swap-and-len, 6, 'sees a reassignment made by a nested call';
is $h.add(a => 1), 1, 'container attribute method call';
is $h.add(b => 2), 2, 'container attribute mutated in place';
