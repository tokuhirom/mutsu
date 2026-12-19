use Test;

plan 21;

# A sub with plain `@x`/`%x` positionals and named parameters (the
# Math::NIntegrate `length-calc-md(@a, @b, :$mid-point, ...)` shape), called
# repeatedly so the call site settles.

sub f(@a, @b, Bool:D :$mid-point = False, :$wp = Num) {
    "{@a.elems}/{@b.elems}/{$mid-point}/{$wp.^name}"
}
my @x = 1, 2, 3; my @y = 4;
is (^10).map({ f(@x, @y) }).unique.join(','), '3/1/False/Num', 'defaults';
is (^10).map({ f(@x, @y, :mid-point, wp => 1e0) }).unique.join(','), '3/1/True/Num',
    'named arguments';
is f((1, 2), [3]), '2/1/False/Num', 'a List and an array literal';

# The parameter is the caller's container.
sub add(@a, :$v = 9) { @a.push($v); @a.elems }
my @c = 1;
add(@c) for ^3;
is @c.join(','), '1,9,9,9', 'push through the parameter reaches the caller';
add(@c, :v(5));
is @c.tail, 5, 'with a named argument';

sub set-key(%h, :$k = 'a') { %h{$k} = 1; %h.elems }
my %h;
set-key(%h) for ^2;
set-key(%h, k => 'b');
is %h.keys.sort.join(','), 'a,b', '%h parameter is the caller hash';

# Arguments the light bind does not take keep the binder's behavior.
sub g(@a, :$n = 0) { @a.^name ~ ':' ~ @a.elems }
is g(1..3), 'Range:3', 'a Range binds as itself';
my $int = 42;
throws-like { g($int) }, X::TypeCheck::Binding, 'a scalar for @a is refused';
sub hh(%h, :$n = 0) { %h.elems }
my $arr = [1, 2];
throws-like { hh($arr) }, X::TypeCheck::Binding, 'an Array for %h is refused';
my %oh{Mu} = (1) => 2;
is hh(%oh), 1, 'an object hash';

# A typed container keeps its element type through the parameter.
my Int @ints = 1, 2;
sub push-str(@a, :$x = 'no') { @a.push($x) }
throws-like { push-str(@ints) }, X::TypeCheck, 'element type still checked';
is @ints.elems, 2, 'nothing was pushed';

# The parameter's name in a closure, and VAR.name of the bound container.
sub cl(@a, :$k = 1) { my &c = { @a.elems + $k }; c() }
is cl([1, 2, 3]), 4, 'closure sees the parameter';
sub vn(@a, :$k) { @a.VAR.name }
is vn(@x), '@x', 'VAR.name is the caller variable';
is (^5).map({ f(@x, @y, wp => Int) }).unique.join(','), '3/1/False/Int', 'type object named';

# A `:D` named parameter with a constant default.
sub d(Bool:D :$flag = False, Int:D :$n = 3) { "$flag/$n" }
is (^5).map({ d() }).unique.join(','), 'False/3', ':D defaults';
is (^5).map({ d(:flag, n => 7) }).unique.join(','), 'True/7', ':D supplied';
throws-like { d(flag => Bool) for ^3 }, X::Parameter::InvalidConcreteness,
    'a type object for a :D named is refused';
throws-like { d(n => 'x') for ^3 }, X::TypeCheck::Binding::Parameter,
    'a wrong type for a :D named is refused';
sub dn(Int:D :$n) { $n.defined }
throws-like { dn() }, Exception, 'a :D named without default, omitted';
sub u(Int:U :$t = Int) { $t.^name }
is (^3).map({ u() }).unique.join(','), 'Int', ':U named default';
