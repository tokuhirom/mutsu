use Test;

# Methods called often enough for their type feedback to settle run as a
# compiled body of the specializing tier (ADR-22739 S2): setters that store
# attributes and return `self`. Each check below calls the method past the
# settle point, then calls it with something the compiled body may not take;
# the call must then behave exactly as the method's frame does.

plan 14;

my constant N = 1500;

class Node {
    has $.key;
    has $.value;
    method setKey($k) { $!key = $k; self }
    method setValue($v) { $!value = $v; self }
}

my $n = Node.new(key => 'a', value => 0);
my $same = True;
for ^N -> $i { $same = False unless $n.setKey("k$i") === $n }
ok $same, 'a compiled setter returns the receiver itself';
is $n.key, 'k' ~ (N - 1), 'the last store is the one kept';
is $n.setKey('x').setValue(42).value, 42, 'chained setters store on one object';
is $n.key, 'x', 'and the first setter of the chain stored too';

class Counter {
    has $.total = 0;
    method bump($d) { $!total = $!total + $d; self }
}
my $c = Counter.new;
$c.bump($_) for ^N;
is $c.total, [+](^N), 'a store computed from an attribute and an argument';
$c.bump(0.5);
is $c.total, [+](^N) + 0.5, 'an argument of another kind takes the frame';

class Typed {
    has Int $.n = 0;
    method set($v) { $!n = $v; self }
}
my $t = Typed.new;
$t.set($_) for ^N;
is $t.n, N - 1, 'typed attribute stores through the compiled body';
throws-like { $t.set('nope') }, X::TypeCheck::Assignment,
    'a value the attribute refuses still dies';
is $t.n, N - 1, 'and leaves the attribute as it was';

subset Pos of Int where * > 0;
class Checked {
    has $.v = 1;
    method set(Pos $x) { $!v = $x; self }
}
my $k = Checked.new;
$k.set($_ + 1) for ^N;
throws-like { $k.set(-3) }, X::TypeCheck::Binding,
    'a subset parameter is still checked for an argument of the same kind';
is $k.v, N, 'the refused call stored nothing';

class Pair2 {
    has $.x = 0;
    method copy-from($o) { $!x = $o.x; self }
}
my $src = Pair2.new(x => 9);
my $dst = Pair2.new;
$dst.copy-from($src) for ^N;
is $dst.x, 9, 'a store of another object\'s accessor';

class Sub2 is Node { }
my $s = Sub2.new(key => 'a', value => 0);
$s.setKey($_) for ^N;
is $s.key, N - 1, 'a subclass receiver gets its own compiled call';

my $m = Node.new(key => 'a', value => 0) but role { method tag { 'mixed' } };
$m.setKey('z');
is $m.key, 'z', 'a mixin receiver takes the setter too';
