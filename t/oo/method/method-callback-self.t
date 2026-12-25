# A `.map`, `.grep` or `.first` block written in a method keeps that method's
# `self`, `$!attr` and `::?CLASS`, whoever runs it and whenever.
use Test;

plan 24;

class Other {
    has $.tag = 'other';
    method drain($seq) { my @r = $seq.list; @r }
    method run(&f, *@items) { @items.map(&f).List }
    method keep(&f, *@items) { @items.grep(&f).List }
    method pick(&f, *@items) { @items.first(&f) }
}

class C {
    has $.tag = 'mine';
    has $!n = 10;
    has @.p = 1, 2, 3;
    has $.seen = 0;
    method add($x) { $x + $!n }
    method plain() { @!p.map({ $_ + 1 }).List }
    method attr() { @!p.map({ $_ + $!n }).List }
    method call() { @!p.map({ self.add($_) }).List }
    method bang() { @!p.map({ $!n + $_ }).grep({ $_ > $!n + 1 }).List }
    method who() { @!p.map({ self.tag ~ $_ }).List }
    method cls() { @!p.map({ ::?CLASS.^name ~ $_ }).List }
    method lazy() { @!p.map({ $!tag ~ $_ }) }
    method lazy-grep() { @!p.grep({ $_ > $!n - 8 }) }
    method block() { return { $!tag ~ $_ } }
    method pred() { return { $_ == $!n } }
    method first() { @!p.first({ $_ + $!n == 12 }) }
    method nested() { @!p.map({ my $o = $_; (1, 2).map({ $_ * $o + $!n }).List }).List }
    method count() { @!p.map({ $!seen++; $_ }).eager; $!seen }
    method tail() { my @r = [1, 2], [3, 4]; @r.map({ $_[0] }).List }
    method set() { my @r = 1, 2; @r.map({ $_ = $!n }).eager; @r }
    method die-in() { @!p.map({ die "at $_" if $_ == 2; $_ }).eager }
    method ret() { @!p.map({ return self.tag if $_ == 2; $_ }).eager; 'none' }
    method stop() { @!p.map({ last if $_ == 3; $_ + $!n }).List }
    method param() { @!p.map(-> $x { $x + $!n }).List }
    method two() { (1, 2, 3, 4).map(-> $a, $b { $a + $b + $!n }).List }
}

my $c = C.new;
my $o = Other.new;
is-deeply $c.plain, (2, 3, 4), 'a block that uses nothing of the object';
is-deeply $c.attr, (11, 12, 13), 'an attribute';
is-deeply $c.call, (11, 12, 13), 'a call on self';
is-deeply $c.bang, (12, 13), 'attributes in .map and .grep';
is-deeply $c.who, <mine1 mine2 mine3>.map(*.Str).List, 'an accessor of self';
is-deeply $c.cls, ('C1', 'C2', 'C3'), '::?CLASS';
is-deeply $o.drain($c.lazy), ['mine1', 'mine2', 'mine3'], 'a Seq another object reads';
is-deeply $o.drain($c.lazy-grep), [3], 'a .grep another object reads';
is-deeply $o.run($c.block, 1, 2), ('mine1', 'mine2'), 'a block another object maps with';
is-deeply $o.keep($c.pred, 9, 10), (10,), 'greps with';
is $o.pick($c.pred, 9, 10), 10, 'looks with';
is $c.first, 2, '.first';
is-deeply $c.nested, ((11, 12), (12, 14), (13, 16)), 'a .map in a .map';
is $c.count, 3, 'a block that writes an attribute';
is $c.count, 6, 'again';
is-deeply $c.tail, (1, 3), 'a subscript of the element';
is-deeply $c.set, [10, 10], 'a write to the element';
throws-like { $c.die-in }, X::AdHoc, message => 'at 2', 'an exception';
is $c.ret, 'mine', '`return` leaves the method';
is-deeply $c.stop, (11, 12), '`last`';
is-deeply $c.param, (11, 12, 13), 'a parameter';
is-deeply $c.two, (13, 17), 'two parameters';
is-deeply (^3).map({ $c.attr }).List, ((11, 12, 13) xx 3).List, 'called from a block';
is-deeply C.new(tag => 'b').who, ('b1', 'b2', 'b3'), 'another object';
