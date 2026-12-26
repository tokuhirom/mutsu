use Test;

# A multi method picks its native candidate for a native argument and the boxed
# one for a boxed argument (#23866). mutsu boxes both, so the call site tells
# them apart. Every expected value is rakudo's.

plan 48;

class C {
    multi method b(int $x)  { 'int' }
    multi method b(Int $x)  { 'Int' }
    multi method n(num $x)  { 'num' }
    multi method n(Num $x)  { 'Num' }
    multi method s(str $x)  { 'str' }
    multi method s(Str $x)  { 'Str' }
    multi method any(int $x) { 'int' }
    multi method any($x)     { 'Any' }
    multi method two(int $a, int $b) { 'ii' }
    multi method two(Int $a, Int $b) { 'II' }
    multi method u(uint $x) { 'uint' }
    multi method u(int $x)  { 'int' }
    multi method u(Int $x)  { 'Int' }
    multi method rw(int $x is rw) { $x = 9; 'rw' }
    multi method rw(Int $x)       { 'Int' }
    multi method only-int(int $x) { 'int' }
    method plain(int $x) { 'plain' }
}
my int $u = 1;
my uint $q = 3;
my num $f = 1e0;
my str $z = 'a';
my int @a = 1, 2;
my num @n = 1e0, 2e0;
my Int $B = 5;
my $i = 1;

# Variables, elements and results of native arithmetic.
is C.b($u), 'int', 'a native variable';
is C.b($B), 'Int', 'a boxed variable';
is C.b($i), 'Int', 'an untyped variable';
is C.b(5), 'Int', 'a literal';
is C.b($u = 1), 'int', 'an assignment to a native variable';
is C.b(my int $ = 3), 'int', 'an anonymous native declaration';
is C.n($f), 'num', 'a num variable';
is C.n(1e0), 'Num', 'a Num literal';
is C.s($z), 'str', 'a str variable';
is C.s('a'), 'Str', 'a Str literal';
is C.b(@a[0]), 'int', 'an element of a native array';
is C.b(@a[$i]), 'int', '... at a variable index';
is C.n(@n[0]), 'num', 'an element of a num array';
is C.b($u + 1), 'int', 'native arithmetic';
is C.b($B + 1), 'Int', 'boxed arithmetic';
is C.b(($u)), 'int', 'a native variable in parentheses';
is C.u($q), 'uint', 'a uint variable';
is C.u($u), 'int', 'an int variable beside a uint candidate';
is C.any($u), 'int', 'an int beside an untyped candidate';
is C.any(3), 'Any', 'a boxed value beside an untyped candidate';
is C.two($u, $u), 'ii', 'two native arguments';
is C.two($u, 3), 'II', 'a native and a boxed argument';
is C.plain(5), 'plain', 'an only method takes a boxed value';
is C.plain($u), 'plain', '... and a native one';

# An `is rw` candidate needs the variable.
is C.rw($u), 'rw', 'is rw takes a native variable';
is $u, 9, '... and writes it';
is C.rw($u + 1), 'Int', 'the value of an expression is no container';
$u = 1;

# The same call site or the same argument types, with either kind of argument.
is (^3).map({ $_ == 1 ?? C.b($B) !! C.b($u) }).join(','), 'int,Int,int', 'one after the other';
is (^2).map({ C.b($u) ~ C.b($B) }).join(','), 'intInt,intInt', 'both in one statement';
sub native-call { C.b($u) }
sub boxed-call  { C.b($B) }
is (native-call, native-call, boxed-call, boxed-call, native-call).join(','),
    'int,int,Int,Int,int', 'a boxed call between native ones';

# Where the variable lives.
sub in-a-sub { my int $r = 1; C.b($r) }
is in-a-sub(), 'int', "a sub's variable";
sub parameter(int $p) { C.b($p) }
is parameter(3), 'int', 'a native parameter';
class Holder {
    has int $.z = 3;
    has int @!e = 1, 2;
    method local     { my int $r = 1; C.b($r) }
    method closure   { my int $r = 1; my $f = { C.b($r) }; $f() }
    method attribute { C.b($!z) }
    method sum       { C.b($!z + 1) }
    method accessor  { C.b($.z) }
    method element   { C.b(@!e[0]) }
}
is Holder.new.local, 'int', "a method's variable";
is Holder.new.closure, 'int', '... captured by a closure';
is Holder.new.attribute, 'int', 'a native attribute';
is Holder.new.sum, 'int', 'arithmetic over a native attribute';
is Holder.new.accessor, 'Int', 'an accessor gives a boxed value';
is Holder.new.element, 'int', 'an element of a native array attribute';
role HasNative { has int $!r = 1; method m { C.b($!r) } }
class Composed does HasNative { }
is Composed.new.m, 'int', 'a native attribute of a role';

# Other ways to make the call.
my $name = 'b';
is C."$name"($u), 'int', 'by a name in a string';
is C.new.b($u), 'int', 'on an instance';
is C.?b($u), 'int', 'with .?';
is C.C::b($u), 'int', 'qualified';
my $method = C.^lookup('only-int');
is C.$method($u), 'int', 'through a method object';
is $method(C, $u), 'int', '... called with the invocant';
is (C.new xx 2)>>.only-int($u).join(','), 'int,int', 'with a hyper call';

# A native value of another kind fits no candidate.
throws-like { C.only-int($f) }, X::Multi::NoMatch, 'a num for an int parameter';
is C.only-int($u), 'int', 'an int for it';
