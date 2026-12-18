use Test;

# A planned method whose body creates closures runs in the lean method
# frame (#18267). Each method is called several times so the call plan is
# installed and replayed.

plan 13;

class Heap {
    has &.cmp;
    has $.n = 0;
    has @.log;

    method setup(Mu $a, Mu $b --> Nil) {
        return if &!cmp.defined;
        my &source = -> $x, $y { $x <=> $y };
        my $r = &source($a, $b);
        if $r ~~ Order {
            &!cmp = -> Mu $x, Mu $y --> Bool:D { &source($x, $y) === Less };
        }
        Nil
    }
    method less($a, $b) { self.setup($a, $b); &!cmp($a, $b) }

    method adder($k) { -> $x { $x + $k } }
    method counter() { my $c = 0; -> { ++$c } }
    method bump() { my $f = { $!n++ }; $f() for ^3; $!n }
    method sum-sq(@xs) { @xs.map(-> $v { $v * $v }).sum }
    method early($v) { (1, 2, 3).map(-> $x { return $x * 10 if $x == $v; $x }).eager; -1 }
    method topic() { (1, 2, 3).map({ $_ + 1 }).List }
    method record($v) { @!log.push: { "saw $v" }; @!log.elems }
    method with-self() { my &g = { self.n }; g() }
}

my $h = Heap.new;
ok $h.less(1, 2), 'a comparator closure built on the first call';
ok !$h.less(3, 2), 'the stored closure on later calls';
ok $h.less(-1, 0) && !$h.less(0, 0), 'and again';

my @adders = (1..5).map({ $h.adder($_) });
is @adders.map({ $_(10) }).join(','), '11,12,13,14,15', 'each closure keeps its own parameter';

my $c1 = $h.counter; my $c2 = $h.counter;
$c1() for ^3;
is "{$c1()} {$c2()}", '4 1', 'each call gets a fresh `my` the closure shares';

$h.bump for ^2;
is $h.bump, 9, 'a closure writing an attribute';

is $h.sum-sq([1, 2, 3]), 14, 'a map block over a parameter';
is $h.sum-sq([4]), 16, 'again with another argument';

is $h.early(2), 20, '`return` inside a closure returns from the method';
is $h.early(9), -1, 'and falls through when not taken';

is $h.topic.join(','), '2,3,4', '`$_` in a block inside the method';
is $h.with-self, $h.n, 'a closure reading self';

$h.record($_) for <a b c>;
is $h.log.map({ $_() }).join(','), 'saw a,saw b,saw c', 'closures stored in an attribute keep their parameter';
