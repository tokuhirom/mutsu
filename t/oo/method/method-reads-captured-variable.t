use Test;

# A method that reads a variable of the scope around its class.

plan 41;

# Each shape runs often enough to be compiled.
my constant N = 200;

my $q = 4;
my @list = 10, 20, 30;
my %map = a => 1, b => 2;
class Top {
    has $.v = 3;
    method plus($x)    { $q + $x }
    method both($x)    { $q + $!v + $x }
    method elem($i)    { @list[$i] }
    method first()     { @list[0] }
    method key($k)     { %map{$k} }
    method fixed()     { %map<b> }
    method own-key($k) { my $j = $k; %map{$j} }
    method second($i, $k) { %map{$k} + $i }
    method set($x)     { $q = $x }
    method bump()      { $q++; $q }
    method around($x)  { my $before = $q; self.set($x); $before ~ '-' ~ $q }
    method all()       { @list.elems }
    method pick($x)    { $x > 2 ?? $q !! $x }
}
my $t = Top.new;
my $r;

$r = $t.plus($_) for ^N;           is $r, 203, 'a scalar';
$r = $t.both($_) for ^N;           is $r, 206, 'beside an attribute';
$r = $t.elem($_ % 3) for ^N;       is $r, 20, 'an array element by a parameter';
$r = $t.first for ^N;              is $r, 10, 'an array element by a constant';
$r = $t.key('b') for ^N;           is $r, 2, 'a hash element by a parameter';
$r = $t.fixed for ^N;              is $r, 2, 'a hash element by a constant';
$r = $t.own-key('a') for ^N;       is $r, 1, 'a hash element by a variable of the method';
$r = $t.second($_, 'b') for ^N;    is $r, 201, 'a hash element by the second parameter';
$r = $t.all for ^N;                is $r, 3, 'a method call on the array';
$r = $t.pick($_ % 5) for ^N;       is $r, 4, 'on one branch';

$q = 100;
is $t.plus(1), 101, 'an assignment outside is seen';
$t.set(7);
is $t.plus(1), 8, 'and one inside another method';
$r = $t.around($_) for ^N;
is $r, '198-199', 'a store by a callee between two reads';
$q = 0; $r = $t.bump for ^N;
is $r, N, 'a method that steps the variable';
is $q, N, 'steps it outside too';
push @list, 40;
is $t.elem(3), 40, 'a push outside is seen';
@list = 5, 6;
is $t.elem(0), 5, 'so is a new list';
is-deeply $t.elem(9), Any, 'past the end';
%map<c> = 9;
is $t.key('c'), 9, 'a new key';
is-deeply $t.key('zz'), Any, 'a missing key';

$q = (1, 2, 3);
is-deeply $t.pick(3), (1, 2, 3), 'a List';
$q = 'str';
is $t.pick(3), 'str', 'a Str';
$q = Int;
is-deeply $t.pick(3), Int, 'a type object';
$q = Nil;
is-deeply $t.pick(3), Any, 'Nil assigned';

# The caller's own variable of the name.
{
    my $q = 1000;
    my %map = a => 77;
    is-deeply $t.pick(3), Any, "the caller's variable is not read";
    is $t.key('a'), 1, "nor its hash";
    for ^3 -> $q { $r = $t.pick(3) }
    is-deeply $r, Any, "nor its loop parameter";
}

# A class of a routine reads the latest activation.
sub make($k) {
    my $m = $k * 2;
    my class In { method k() { $k }; method m($x) { $m + $x } }
    In
}
my $one = make(5).new;
$r = $one.k for ^N;        is $r, 5, "a routine's parameter";
$r = $one.m($_) for ^N;    is $r, 209, "a routine's variable";
my $two = make(6).new;
is $two.k, 6, 'after the next call of the routine';
is $two.m(1), 13, 'and its variable';

# A variable of the class body, spelled like one outside.
my $s = 'outer';
class Inner { my $s = 'inner'; method s() { $s }; method q() { $q } }
$q = 5;
$r = Inner.s for ^N;  is $r, 'inner', "the class body's own variable";
$r = Inner.q for ^N;  is $r, 5, 'beside the outer one';

# A role's method, and an inherited one.
role R { method rq($x) { $q + $x } }
class WithRole does R { }
class Child is Top { }
$r = WithRole.new.rq($_) for ^N;  is $r, 204, "a role's method";
$r = Child.new.plus($_) for ^N;   is $r, 204, 'an inherited method';

# A term, a constant and an `our` variable.
my \term = 11;
constant C = 12;
our $o = 13;
class Terms { method t() { term }; method c() { C }; method o() { $o } }
$r = Terms.t for ^N;  is $r, 11, 'a sigilless term';
$r = Terms.c for ^N;  is $r, 12, 'a constant';
$r = Terms.o for ^N;  is $r, 13, 'an `our` variable';
$o = 14;
is Terms.o, 14, 'an `our` variable assigned';

# Code in the variable, and a Proxy bound to it.
my $code = { $^a + 1 };
my $reads = 0;
my $p := Proxy.new(FETCH => method { ++$reads }, STORE => method ($v) { });
class Codes { method c($x) { $code($x) }; method p() { $p } }
$r = Codes.c($_) for ^N;  is $r, 200, 'code in the variable';
my $a = +Codes.p;
$r = +Codes.p for ^N;
ok $r > $a, 'a Proxy is asked each time';
