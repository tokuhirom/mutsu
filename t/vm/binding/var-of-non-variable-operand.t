use Test;

# `.VAR` of an operand that is not a variable compiles to the MopMacro op
# (ADR-22082): a call's returned container, an element, an item, a Proxy.

plan 12;

my $g = 5;
sub g() is rw { $g }
sub f() { 42 }
is g().VAR.^name, 'Scalar', 'an is rw sub returns its container';
is f().VAR.^name, 'Int', 'a plain sub returns a value, which is its own .VAR';
my @a = 1, 2;
is @a.head.VAR.^name, 'Scalar', '.head returns the element container';
is @a[0].VAR.^name, 'Scalar', 'an element is a container';
is $(1, 2).VAR.^name, 'Scalar', 'an item is a Scalar container';
is %(a => 1).VAR.^name, 'Hash', 'a plain hash is its own .VAR';

class C { has $.a is rw = 3; method get() { self.a.VAR } }
is C.new.get.^name, 'Scalar', 'an is rw accessor returns its attribute container';
is C.new.a.VAR.^name, 'Scalar', 'so does a direct accessor call';

my Int $t;
is $t.VAR.of.^name, 'Int', 'a typed variable reports its type';

my $p := Proxy.new(FETCH => -> $ { 7 }, STORE => -> $, $ { });
is $p.VAR.^name, 'Proxy', '.VAR of a Proxy does not FETCH';

class V { method VAR() { 'user' } }
is V.new.VAR.^name, 'V', 'a plain .VAR is a macro, not a call of the user method';
is V.new."VAR"(), 'user', 'the quoted call reaches the user method';
