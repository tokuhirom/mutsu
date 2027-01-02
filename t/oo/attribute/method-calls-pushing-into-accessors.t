use v6;
use Test;

# Calls on what an accessor returned, whose argument is computed after it, and
# `@list.all ~~ T`, in method bodies that run often enough to be compiled.

plan 22;

class Node {
    has Str $.key is rw;
    has %.children;
    has @.items;
    has $.slot is rw;
    has $.calls = 0;

    method count { $!calls++; $!calls }
    method refill { %!children = z => 26; 'y' => 25 }
    method grow(--> Pair) { @!items.push('grown'); 'g' => 1 }

    method add(Node $n) { self.children.push: ($n.key => $n); %!children.elems }
    method add-to($to, Node $n) { $to.children.push: ($n.key => $n); $to.children.elems }
    method make(@names) {
        my Node $res = Node.new(key => @names[* - 1]);
        for @names[^(* - 1)].reverse -> $c {
            my %children = $res.key => $res;
            $res = Node.new(key => $c, :%children);
        }
        my Node $top = Node.new(key => 'ROOT');
        $top.children.push: ($res.key => $res);
        return $top;
    }
    method refilled { my $n = Node.new; $n.children.push: $n.refill; $n.children }
    method grown { my $n = Node.new; $n.items.push: $n.grow.key; $n.items }
    method both($x) {
        my $n = Node.new;
        $n.items.push: $x + 1;
        $n.children.push: ($x => $x * 2);
        $n.items.push: $n.children{$x};
        $n.items.join('|')
    }
    method scalar-slot {
        my $n = Node.new(slot => [1, 2]);
        $n.slot.push: $n.slot.elems;
        $n.slot
    }
    method rebound-slot {
        my $n = Node.new(slot => [1, 2]);
        $n.slot.push: do { $n.slot = [7]; 3 };
        $n.slot
    }
    method looped(@k) {
        my $n = Node.new;
        for @k -> $k {
            $n.children.push: ($k => $k.uc) unless $n.children{$k}:exists;
            $n.items.push: $n.children.elems;
        }
        $n.items.join(',') ~ ':' ~ $n.children.values.sort.join
    }
    method collide { my $n = Node.new; for 1, 2 -> $i { $n.children.push: ('a' => $i) }; $n.children<a> }
    method dies { my $n = Node.new; $n.children.push: ('a' => die 'arg'); CATCH { default { return .message } } }
    method undefined($n) { $n.children.push: ('a' => 1); CATCH { default { return 'X' } } }

    method strings(@c) { my Node $n = Node.new; if not @c.all ~~ Str { return 'no' }; 'yes' }
    method any-int(@c) { my Node $n = Node.new; (@c.any ~~ Int).so }
    method none-int(@c) { my Node $n = Node.new; (@c.none ~~ Int).so }
    method one-int(@c) { my Node $n = Node.new; (@c.one ~~ Int).so }
    method junction(@c) { my Node $n = Node.new; my $j = @c.all; @c[0] = 9; $j.raku }
}

sub held($x is rw) { -> { $x = 'w' } }
sub many(&c) { my $r; $r = c() for ^400; $r }

# (No variable here is named as one of a method: that alone keeps a body out.)
my $kept;
many { $kept = Node.new; $kept.add(Node.new(key => 'k')) };
is $kept.children<k>.key, 'k', 'self.children.push: a pair of a parameter';
is many({ Node.add-to(Node.new, Node.new(key => 'k')) }), 1, 'the children of a parameter';
my $made = many { Node.make(<a b c d>) };
is $made.children<a>.children<b>.children<c>.children<d>.key, 'd', 'a chain made in a loop';
is $made.children.elems, 1, 'one child at the top';
is-deeply many({ Node.refilled.sort.List }), (y => 25, z => 26), 'the argument refills the receiver';
is-deeply many({ Node.grown.List }), <grown g>, 'the argument pushes to the receiver first';
is many({ Node.both(3) }), '4|6', 'two receivers in turn';
is-deeply many({ Node.scalar-slot }), [1, 2, 2], 'an Array in a scalar attribute';
is-deeply many({ Node.rebound-slot }), [7, 3], 'an argument that replaces that Array';
is many({ Node.looped(<a b a c>) }), '1,2,2,3:ABC', 'in a loop, under a condition';
is-deeply many({ Node.collide.List }), (1, 2), 'a key pushed twice';
is many({ Node.dies }), 'arg', 'an argument that dies';
is many({ Node.undefined(Node) }), 'X', 'no object';

my @s = <a b c d>;
is many({ Node.strings(@s) }), 'yes', 'all of them strings';
is many({ Node.strings([1, 'a']) }), 'no', 'not all of them strings';
my $w = held(@s[1]);
is many({ Node.strings(@s) }), 'yes', 'an element whose container is held';
@s[1] = 3;
is many({ Node.strings(@s) }), 'no', 'that element changed its type';
is many({ Node.any-int(@s) }), True, 'any';
is many({ Node.none-int(@s) }), False, 'none';
is many({ Node.one-int(@s) }), True, 'one';
is many({ Node.strings([]) }), 'yes', 'an empty list';
is many({ my @c = 1, 2; Node.junction(@c) }), 'all(1, 2)', 'a Junction keeps the values it was made of';
