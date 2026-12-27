use Test;

# A parameter typed `T()` keeps an argument that already is a `T` and converts
# every other one, on every call of the method, whatever the calls before it
# were given.

plan 36;

class S { method Str { 'S!' }; method Int { 42 }; method Num { 1.5e0 } }
class SubStr is Str { }
enum E <a b>;

class C {
    method s(Str() $x)          { $x.^name ~ ':' ~ $x }
    method i(Int() $x)          { $x.^name ~ ':' ~ $x }
    method d(Str:D() $x)        { $x.^name ~ ':' ~ $x }
    method r(Real() $x)         { $x.^name ~ ':' ~ $x }
    method n(Num() $x, $y = 2)  { $x.^name ~ ':' ~ ($x + $y) }
    method two(Str() $x, Int() $y, :$z = 'z') { "$x.^name() $y.^name() $x$y$z" }
    method opt(Str() $x = 5)    { $x.^name ~ ':' ~ $x }
    method w(Str() $x where *.chars > 1) { $x }
    method ro(Str() $x)         { $x = 'q'; $x }
    method cp(Str() $x is copy) { $x ~= 'q'; $x }
    method later(Str() $x)      { my &f = { $x ~ '!' }; f() }
    multi method mm(Str() $x)   { "one $x" }
    multi method mm(Str() $x, Int() $y) { "two $x {$y + 1}" }
}

my $o = C.new;

sub kinds($m, @args) { @args.map({ $o."$m"($_) }).join(' ') }

for ^2 {
    is $o.s('a'), 'Str:a', 'a Str stays';
    is $o.s(3), 'Str:3', 'an Int is converted';
    is $o.s(S.new), 'Str:S!', 'an object is converted by its method';
    is $o.i(7), 'Int:7', 'an Int stays';
    is $o.i('8'), 'Int:8', 'a Str is converted';
    is $o.i(2 ** 70), 'Int:1180591620717411303424', 'a big Int stays';
    is $o.d('a'), 'Str:a', 'Str:D() keeps a Str';
    is $o.d(4), 'Str:4', 'Str:D() converts an Int';
}

is kinds('s', ('a', 1, 'b', <2>, a, SubStr.new(:value<v>), 2.5, 'c')),
    'Str:a Str:1 Str:b IntStr:2 Str:a SubStr:v Str:2.5 Str:c', 'one call site, many kinds';
is kinds('i', (1, '2', <3>, True, b, 2.7, 4)),
    'Int:1 Int:2 IntStr:3 Bool:True E:b Int:2 Int:4', 'the same for Int()';
is kinds('r', (1, 1.5, 2e0, '3', True)), 'Int:1 Rat:1.5 Num:2 Int:3 Bool:True', 'the same for Real()';

is $o.n(1e0), 'Num:3', 'Num() before a default';
is $o.n(1, 5), 'Num:6', 'and with both given';
is $o.two('a', 1), 'Str Int a1z', 'two coercing parameters, both kept';
is $o.two('a', '1'), 'Str Int a1z', 'the second converted';
is $o.two(1, 1, z => 'y'), 'Str Int 11y', 'the first converted, with a named argument';
is $o.two('a', 2, z => 'y'), 'Str Int a2y', 'both kept, with a named argument';
is $o.opt, 'Str:5', 'a default is converted';
is $o.opt('x'), 'Str:x', 'and not used when an argument is given';
is $o.w('ab'), 'ab', 'a where clause after the coercion';
is $o.w(12), '12', 'sees the converted value';
dies-ok { $o.w('a') }, 'and refuses a value';
dies-ok { $o.ro('a') }, 'the parameter is readonly';
is $o.cp('a'), 'aq', 'a copy can be written';
is $o.later('a'), 'a!', 'a closure sees it';
is $o.mm('a'), 'one a', 'a multi candidate';
is $o.mm('a', 3), 'two a 4', 'and one with two';
is $o.mm('a', '3'), 'two a 4', 'and with a converted one';
