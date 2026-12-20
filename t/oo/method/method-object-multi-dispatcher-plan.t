use Test;

# A multi method's dispatcher object (`.^lookup`, and the `.assuming(self)` a
# role hands out for one) called on an instance of its own class dispatches
# among the candidates exactly as the plain method call does.

plan 12;

role Dist {
    multi method d(@a, @b --> Numeric) { [+] (@a Z- @b).map(* ** 2) }
    multi method d(Str $a, Str $b --> Numeric) { $a.chars - $b.chars }
}
class K does Dist {
    multi method d(Int $a, Int $b --> Numeric) { $a - $b }
    method getter(Str $name) { self.^lookup($name).assuming(self) }
}

my $k = K.new;
my &f = $k.getter('d');
is f([1, 2], [0, 0]), 5, 'assumed dispatcher: role candidate on arrays';
is f('abcd', 'a'), 3, 'assumed dispatcher: role candidate on strings';
is f(7, 2), 5, 'assumed dispatcher: class candidate on ints';
is f([3], [1]), 4, 'assumed dispatcher: arrays again after other shapes';

my $m = $k.^lookup('d');
is $m($k, [1, 1], [0, 0]), 2, 'dispatcher object called with the invocant';
is $m($k, 10, 4), 6, 'dispatcher object picks the class candidate';
dies-ok { $m($k, 1.5, 2.5) }, 'no candidate matches: dispatch fails';

class Sub is K {
    multi method d(Int $a, Int $b --> Numeric) { 100 }
}
my $s = Sub.new;
is $m($s, 7, 2), 5, 'parent dispatcher on a subclass instance keeps the parent candidates';
is $s.d(7, 2), 100, 'the subclass call itself picks its own candidate';

class Counter {
    has $.n = 0;
    multi method bump(Int $by) { $!n += $by; self }
    multi method bump() { $!n++; self }
}
my $c = Counter.new;
my &b = $c.^lookup('bump').assuming($c);
b(5) for ^3;
b();
is $c.n, 16, 'assumed dispatcher writes the invocant attribute';

class Chain {
    multi method v(Int $x) { 'int' }
    multi method v(Cool $x) { 'cool:' ~ callsame() }
    multi method v(Any $x) { 'any' }
}
my $ch = Chain.new;
my $v = $ch.^lookup('v');
is $v($ch, 'x'), 'cool:any', 'callsame from a candidate reached through the dispatcher object';
is $v($ch, 3), 'int', 'narrowest candidate wins through the dispatcher object';
