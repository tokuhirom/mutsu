use Test;

plan 10;

# Methods a class gets from a role -- composed with `does`, or mixed into
# an object with `but` or a runtime `does` -- called often enough to take
# the planned call path. Each still sees its own role's `$?ROLE`, its
# class's `$?CLASS`, the role's attributes and private methods.

role Named {
    has $.label = 'none';
    method role-name { $?ROLE.^name }
    method class-name { $?CLASS.^name }
    method shout { self!loud ~ '!' }
    method !loud { $!label.uc }
    method bump($n) { $n + 1 }
}

class Box does Named { }
class Plain { has $.label = 'plain' }

my $b = Box.new(label => 'box');
is (^5).map({ $b.role-name }).unique.join, 'Named', '$?ROLE in a composed method';
is (^5).map({ $b.class-name }).unique.join, 'Box', '$?CLASS in a composed method';
is (^5).map({ $b.shout }).unique.join, 'BOX!', 'a role private method and attribute';
is (^5).map({ $b.bump($_) }).join(','), '1,2,3,4,5', 'a positional parameter';

my $m = Plain.new but Named;
is (^5).map({ $m.role-name }).unique.join, 'Named', '$?ROLE in a mixin method';
is (^5).map({ $m.shout }).unique.join, 'NONE!', 'the mixin role attribute default';

my $d = Plain.new;
$d does Named;
is (^5).map({ $d.role-name }).unique.join, 'Named', '$?ROLE after a runtime does';

role Up {
    method up { self.parent.?up // self.tag }
}
class Node { has $.parent; has $.tag }
my $root = Node.new(tag => 'root') but Up;
my $mid = Node.new(tag => 'mid', parent => $root) but Up;
my $leaf = Node.new(tag => 'leaf', parent => $mid) but Up;
is (^5).map({ $leaf.up }).unique.join, 'root', 'a recursive mixin method up a chain';

role Counter {
    has $.count is rw = 0;
    method hit { $!count++; self }
}
class Thing does Counter { }
my $t = Thing.new;
$t.hit for ^10;
is $t.count, 10, 'a composed method writes its role attribute';

role Greets { method hi { "hi from {self.^name}" } }
class A does Greets { }
class B does Greets { }
my @who = (^6).map({ ($_ %% 2 ?? A.new !! B.new).hi });
is @who.join('|'), 'hi from A|hi from B|hi from A|hi from B|hi from A|hi from B', 'one role method on two classes at one site';
