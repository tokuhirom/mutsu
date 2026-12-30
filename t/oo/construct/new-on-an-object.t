use Test;

plan 34;

# `$o.new(...)` builds a new object of the object's class, exactly as
# `Class.new(...)` does: nothing of `$o` is carried over.

class P {
    has $.a = 1;
    has $.b;
    has @.l;
    method again()   { self.new(b => 2) }
    method with($v)  { self.new(b => $v, l => (1, 2)) }
    method empty()   { self.new }
}

my $o = P.new(a => 10, b => 20, l => [7]);
for ^3 -> $i {
    my $n = $o.new(b => $i);
    is $n.a, 1, "default, not the receiver's value ($i)";
    is $n.b, $i, "named argument ($i)";
    is $n.l.elems, 0, "a fresh array ($i)";
    nok $n === $o, "another object ($i)";
}
is $o.b, 20, 'the receiver is unchanged';
is $o.again.b, 2, 'self.new in a method';
is $o.with(5).l.elems, 2, 'self.new with a parameter and a list';
nok $o.empty.b.defined, 'self.new without arguments';
is P.again.b, 2, 'the same method on the type object';

{
    my $v = 3;
    my $n = $o.new(b => $v);
    $v = 4;
    is $n.b, 3, 'the attribute does not follow the variable';
}

# A subclass builds the subclass.
class Q is P { has $.c = 'c' }
my $q = Q.new;
is $q.again.^name, 'Q', 'an inherited method builds the subclass';
is $q.new(c => 'd').c, 'd', 'a subclass attribute';

# BUILD and TWEAK run for the new object.
class T { has $.x; has $.log = ''; submethod TWEAK(:$x) { $!log ~= "t$x" } }
my $t = T.new(x => 1);
is $t.new(x => 2).log, 't2', 'TWEAK runs once, on the new object';
is $t.log, 't1', 'and not on the receiver';

# A constructor that takes instances only.
class D { has $.n = 0; multi method new(D:D: :$n!) { D.bless(n => $n + 100) } }
my $d = D.new;
is $d.new(n => 1).n, 101, 'an instance-only new is called on an object';
is D.new.n, 0, 'and not on the type object';
is $d.new.n, 0, 'nor when it does not take the arguments';

# A `new` of the class's own.
class W { has $.v; method new($v) { self.bless(v => $v * 2) } }
my $w = W.new(1);
is $w.new(4).v, 8, 'an own new';

# An attribute that handles `new`.
class I { method new(*%) { "delegated" } }
class H { has $.i handles <new> = I; has $.z }
my $h = H.bless(z => 1);
is $h.new(z => 2), "delegated", "a delegated new (first call)";
is $h.new(z => 2), "delegated", "a delegated new (second call)";

# Positional arguments and required attributes still die.
dies-ok { $o.new(1) }, 'a positional argument';
class R { has $.r is required }
my $r = R.new(r => 1);
dies-ok { $r.new }, 'a missing required attribute';
is $r.new(r => 5).r, 5, 'a required attribute given';
class Ty { has Int $.i }
my $ty = Ty.new(i => 1);
dies-ok { $ty.new(i => 'x') }, 'a type check';

# A method added later wins.
class L { has $.k = 1 }
my $l = L.new;
is $l.new(k => 2).k, 2, 'before the method is added';
L.^add_method('new', method (*%h) { 'added' });
L.^compose;
is $l.new(k => 2), 'added', 'after the method is added';
