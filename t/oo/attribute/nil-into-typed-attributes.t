use Test;

# `$!x = Nil` and type objects stored into attributes, repeated until the
# method runs compiled (#23199).
plan 23;

my constant N = 400;
class P { has $.v }
role R { has Str $!r = 'r'; method rn() { $!r = 'q'; $!r = Nil; $!r } }
class A {
    has $!same = 1;
    has Int $!own = 1;
    method set-a($v) { $!own = $v; $!own }
    method nil-a()   { $!own = 5; $!own = Nil; $!own }
    method any-a()   { $!same = 2; $!same = Nil; $!same }
}
class S is A does R {
    has $.any;       has Int $.i;    has Str $.s;  has Num $.n; has Bool $.b;
    has P $.p;       has Cool $.c;   has UInt $.u; has Int:D $.d = 1;
    has $.def is default(42);     has Int $.di is default(7);
    has Str $!own = 'x';          has Str $!same = 'y';
    has $.x; has Int $.y;
    method z() { 1 }
    method any()  { $!any = 3; $!any = Nil; $!any }
    method i()    { $!i = 3; $!i = Nil; $!i }
    method s()    { $!s = 'a'; $!s = Nil; $!s }
    method n()    { $!n = 1e0; $!n = Nil; $!n }
    method b()    { $!b = True; $!b = Nil; $!b }
    method p($p)  { $!p = $p; $!p = Nil; $!p }
    method c()    { $!c = 3; $!c = Nil; $!c }
    method u()    { $!u = 3; $!u = Nil; $!u }
    method d()    { $!d = Nil }
    method def()  { $!def = 1; $!def = Nil; $!def }
    method di()   { $!di = 1; $!di = Nil; $!di }
    method own()  { $!own = 'b'; $!own = Nil; $!own }
    method after() { $!i = 3; my $k = self.z; $!i = Nil; $!i }
    method both()  { $!any = Nil; $!i = Nil; $!s = 'k'; ($!any, $!i, $!s) }
    method type()  { $!i = 3; $!i = Int; $!i }
    method wrong() { $!i = Str }
    method value() { my $r = ($!i = Nil); $r }
    method two($v) { $!x = $v; $!y = $v }
}
sub hot(&c) { my $r; $r = c() for ^N; $r }
my $o = S.new; my $p = P.new;

ok hot({ $o.any }) === Any, 'untyped';
ok hot({ $o.i }) === Int, 'Int';
ok hot({ $o.s }) === Str, 'Str';
ok hot({ $o.n }) === Num, 'Num';
ok hot({ $o.b }) === Bool, 'Bool';
ok hot({ $o.p($p) }) === P, 'a class';
ok hot({ $o.c }) === Cool, 'Cool';
nok hot({ $o.u }).defined, 'UInt';
is hot({ $o.def }), 42, 'is default';
is hot({ $o.di }), 7, 'is default of a typed attribute';
ok hot({ $o.rn }) === Str, 'an attribute of a role';
ok hot({ $o.after }) === Int, 'after another call';
is-deeply hot({ $o.both }), (Any, Int, 'k'), 'two in one method';
ok hot({ $o.type }) === Int, 'the type object itself';
ok hot({ $o.value }) === Int, 'the value of the store';
ok hot({ $o.nil-a }) === Int, 'the attribute of a parent beside one of that name';
ok hot({ $o.any-a }) === Any, 'an untyped one of a parent';
ok hot({ $o.own }) === Str, 'and that of the child';
is hot({ $o.set-a(9) }), 9, 'a plain store there';
dies-ok { hot({ $o.d }) }, 'Int:D refuses Nil';
dies-ok { hot({ $o.wrong }) }, 'another type object is refused';

class W { has $.w is rw = 1; method clear() { $!w = Nil } }
my $w = W.new;
$w.clear for ^N;
my $held := $w.w;
$held = 5;
$w.clear;
ok $held === Any, 'an alias of the attribute sees the reset';

$o.two($_) for ^N;
is ($o.x, $o.y), (N - 1, N - 1), 'two plain stores';
