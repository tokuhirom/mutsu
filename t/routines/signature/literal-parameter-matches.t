use Test;

# Which arguments a literal parameter takes (#23522).
plan 26;

enum E <A B>;
class I is Int { }
multi z(0) { 'zero' }
multi z(3) { 'three' }
multi z($) { 'any' }
is z(0), 'zero', 'the number';
is z(False), 'zero', 'a Bool is an Int';
is z(True), 'any', 'the other Bool is not 0';
is z(A), 'zero', 'an enum element is an Int';
is z(B), 'any', 'the next one is not 0';
is z(I.new(3)), 'three', 'an instance of a subclass';
is z(0.0), 'any', 'a Rat is no Int';
is z(0e0), 'any', 'nor is a Num';
is z("0"), 'any', 'nor a Str';

multi b(0) { 'zero' }
multi b(Bool) { 'bool' }
is b(False), 'bool', 'a candidate for the type of the argument is narrower';

sub s(0) { 'z' }
is s(False), 'z', 'a sub that is no multi';
my &p = -> 1 { 'p' };
is p(True), 'p', 'a pointy block';
class C { multi method m(0) { 'z' }; multi method m($) { 'a' } }
is C.m(False), 'z', 'a method';
ok (False,) ~~ :(0), 'a signature';

my $three = 3e0;
sub n(NaN) { 'nan' }
is n(NaN), 'nan', 'NaN takes NaN';
dies-ok { n($three) }, 'and no other number';
sub i(Inf) { 'inf' }
dies-ok { i($three) }, 'Inf takes no other number';
sub q(+Inf) { 'inf' }
is q(Inf), 'inf', '+Inf is the same literal';
dies-ok { q($three) }, 'and no slurpy parameter';
multi m(NaN) { 'nan' }
multi m(-Inf) { '-inf' }
multi m($) { 'any' }
is m(-Inf), '-inf', '-Inf';
is m(1e0), 'any', 'a plain Num goes on';

my &pn = -> NaN { 'nan' };
is pn(NaN), 'nan', 'NaN in a pointy block';
dies-ok { pn($three) }, 'and no other number';

# A captured type is the type of what an itemized argument holds.
sub t(::T $x) { { T } }
ok t(Int.item) === Int, 'a type object';
ok t((1, 2).item) === List, 'an itemized List';
my @m = (Int, Str).map(*.item);
is @m.map({ t($_).^name }), <Int Str>, 'each of a list';
