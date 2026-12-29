use Test;

# A method's parameter typed with a class, role or enum is bound on the fast
# method path (#22802). Every shape runs several times in one loop, so
# the later calls replay the plan the first ones made.

plan 66;

enum Mode <fast slow>;
enum Other <left right>;
role R { method r { 'r' } }
class K { has $.v = 1 }
class Sub is K { }
class Does does R { }
subset Even of Int where * %% 2;

class C {
    has $.tag = 'c';
    method k($a, K :$p) { $p.^name ~ ':' ~ $p.defined }
    method kd($a, K:D :$p!) { $p.v }
    method def($a, K :$p = K) { $p.^name ~ ':' ~ $p.defined }
    method comp($a, K :$p = K.new(v => $a)) { $p.v }
    method m($a, Mode :$p) { $p.raku }
    method md($a, Mode :$p = slow) { $p.raku }
    method pk(K $p) { $p.^name ~ ':' ~ $p.defined }
    method pkd(K:D $p) { $p.v }
    method pm(Mode $p) { $p.raku }
    method pmd(Mode:D $p) { $p.raku }
    method pr(R $p) { $p.^name }
    method pe(Even $p, Mode $m) { "$p {$m.raku}" }
    method pu(UInt $p, K $k) { "$p {$k.^name}" }
    method role($a, R :$p) { $p.^name }
    method two($a, K :$p, Mode :$q = fast) { "{$p.^name} {$q.raku} $!tag" }
    method even($a, Even :$p) { $p.raku }
    method body($a, K :$p) { my $x = 0; $x += $_ for ^$a; "$x {$p.^name}" }
    method call($a, K :$p) { self.k($a, :$p) }
    method assign($a, K :$p) { $p = 3 }
    method priv($a, K :$p) { self!inner($a, :$p) }
    method !inner($a, K :$p) { $p.^name }
}

my $c = C.new;
sub each-time(&code) { (^6).map({ code() }).unique.join('|') }

my $k = K.new(v => 7);
my $s = Sub.new(v => 8);

is each-time({ $c.k(1, p => $k) }), 'K:True', 'class: instance';
is each-time({ $c.k(1, p => $s) }), 'Sub:True', 'class: subclass instance';
is each-time({ $c.k(1, p => K) }), 'K:False', 'class: type object';
is each-time({ $c.k(1, p => Sub) }), 'Sub:False', 'class: subclass type object';
is each-time({ $c.k(1) }), 'K:False', 'class: omitted';
is each-time({ $c.kd(1, p => $k) }), '7', 'required :D: given';
is each-time({ $c.def(1) }), 'K:False', 'default: type object';
is each-time({ $c.def(1, p => $k) }), 'K:True', 'default: given';
is each-time({ $c.comp(4) }), '4', 'default: computed from an earlier parameter';
is each-time({ $c.comp(4, p => $k) }), '7', 'default: computed, given';
is each-time({ $c.m(1, p => slow) }), 'Mode::slow', 'enum: given';
is each-time({ $c.m(1, p => Mode) }), 'Mode', 'enum: type object';
is each-time({ $c.m(1) }), 'Mode', 'enum: omitted';
is each-time({ $c.md(1) }), 'Mode::slow', 'enum: default';
is each-time({ $c.md(1, p => fast) }), 'Mode::fast', 'enum: default, given';
is each-time({ $c.role(1, p => Does.new) }), 'Does', 'role: an object that does it';
is each-time({ $c.role(1) }), 'R', 'role: omitted';
is each-time({ $c.two(1, p => $k) }), 'K Mode::fast c', 'two parameters: one given';
is each-time({ $c.two(1, q => slow) }), 'K Mode::slow c', 'two parameters: the other given';
is each-time({ $c.two(1, q => slow, p => $s) }), 'Sub Mode::slow c', 'two parameters: both given';
is each-time({ $c.even(1, p => 4) }), '4', 'subset: a value of it';
is each-time({ $c.body(4, p => $k) }), '6 K', 'a body with a loop';
is each-time({ $c.call(4, p => $s) }), 'Sub:True', 'passed on to another method';
is each-time({ $c.call(4) }), 'K:False', 'an omitted one passed on';
is each-time({ $c.priv(4, p => $s) }), 'Sub', 'a private method';

# After a call that passed, one that must not.
for ^3 {
    throws-like { $c.k(1, p => 5) }, X::TypeCheck::Binding, "class: an Int is refused (call $_)";
}
throws-like { $c.m(1, p => left) }, X::TypeCheck::Binding, 'enum: a value of another enum is refused';
throws-like { $c.m(1, p => 1) }, X::TypeCheck::Binding, 'enum: a plain Int is refused';
throws-like { $c.md(1, p => Other) }, X::TypeCheck::Binding, 'enum: another enum type object is refused';
throws-like { $c.role(1, p => $k) }, X::TypeCheck::Binding, 'role: an object that does not do it is refused';
throws-like { $c.even(1, p => 3) }, X::TypeCheck::Binding, 'subset: a value outside it is refused';
dies-ok { $c.kd(1, p => K) }, ':D: a type object is refused';
dies-ok { $c.kd(1) }, 'required: omitted dies';
dies-ok { $c.assign(1, p => $k) }, 'the parameter is read-only';

# The type is the one the method means, not the caller's.
{
    my class K { has $.mine }
    is each-time({ $c.k(1) }), 'K:False', "omitted: under a caller's type of that name";
    ok $c.def(1) !=== K, "the default is not the caller's type";
    dies-ok { $c.k(1, p => K.new) }, "an instance of the caller's type is refused";
    is each-time({ $c.k(1, p => $k) }), 'K:True', "the method's own type is accepted there";
}

# A role method composed into two classes, and a type of the class's package.
role Has { method h($a, K :$p) { $p.^name ~ self.^name } }
class H1 does Has { }
class H2 does Has { }
is (H1, H2, H1, H2).map({ .new.h(1) }).join(' '), 'KH1 KH2 KH1 KH2', 'a role method in two classes';

class Outer {
    class Inner { }
    method i($a, Inner :$p) { $p.^name }
}
is each-time({ Outer.new.i(1) }), 'Outer::Inner', "a type of the class's own package: omitted";
is each-time({ Outer.new.i(1, p => Outer::Inner.new) }), 'Outer::Inner', 'and given';

# An inherited method, and a multi.
class D is C { }
is each-time({ D.new.k(1, p => $k) }), 'K:True', 'an inherited method';
class M {
    multi method x($a, K :$p!) { 'k' }
    multi method x($a, Mode :$q!) { 'mode' }
}
is (^3).map({ slip M.new.x(1, p => $k), M.new.x(1, q => fast) }).join(' '),
    'k mode k mode k mode', 'a multi told apart by them';

# The same types on positional parameters.
is each-time({ $c.pk($k) }), 'K:True', 'positional class: instance';
is each-time({ $c.pk($s) }), 'Sub:True', 'positional class: subclass instance';
is each-time({ $c.pk(Sub) }), 'Sub:False', 'positional class: subclass type object';
is each-time({ $c.pkd($s) }), '8', 'positional :D: subclass instance';
is each-time({ $c.pm(slow) }), 'Mode::slow', 'positional enum: a value';
is (fast, slow, fast, slow).map({ $c.pm($_).substr(6) }).join(' '), 'fast slow fast slow',
    'positional enum: values taking turns';
is each-time({ $c.pm(Mode) }), 'Mode', 'positional enum: the type object';
is each-time({ $c.pmd(fast) }), 'Mode::fast', 'positional enum :D: a value';
is each-time({ $c.pr(Does.new) }), 'Does', 'positional role: an object that does it';
is each-time({ $c.pe(4, slow) }), '4 Mode::slow', 'beside a subset';
is each-time({ $c.pu(4, $s) }), '4 Sub', 'beside a UInt';
dies-ok { $c.pk(5) }, 'positional class: an Int is refused';
dies-ok { $c.pkd(K) }, 'positional :D: a type object is refused';
dies-ok { $c.pm(left) }, 'positional enum: a value of another enum is refused';
dies-ok { $c.pm(0) }, 'positional enum: a plain Int is refused';
dies-ok { $c.pmd(Mode) }, 'positional enum :D: the type object is refused';
dies-ok { $c.pr($k) }, 'positional role: an object that does not do it is refused';
dies-ok { $c.pe(3, slow) }, 'a subset beside an enum still looks at the value';
dies-ok { $c.pu(-1, $s) }, 'so does a UInt beside a class';

# Two classes of one name, each used by a method of its own scope.
sub scope-a { my class T { }; my class U { method m(T $x) { 'a' } }; (T, U) }
sub scope-b { my class T { }; my class U { method m(T $x) { 'b' } }; (T, U) }
{
    my (\ta, \ua) = scope-a;
    my (\tb, \ub) = scope-b;
    is (^3).map({ slip ua.new.m(ta.new), ub.new.m(tb.new) }).join, 'ababab',
        'lexical classes of one name: each its own';
    dies-ok { ua.new.m(tb.new) }, 'and not the other';
}
