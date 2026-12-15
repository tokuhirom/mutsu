use Test;

# A plain method decontainerizes a Proxy it returns (one FETCH, on every
# method path), while a sunk call of an `is raw` / `is rw` method leaves the
# Proxy it hands back alone (#22297). Counts from rakudo 2026.11.
plan 12;

my $c = 0;
my class AP is Proxy {
    method !S() is raw { self }
    method T() is raw { self }
    method a() { self.VAR!S(); 1 }
    method b() { self.VAR.T(); 1 }
    method d() { self.VAR!S() }
}
my $p := AP.new(FETCH => sub ($) { $c++; 1 }, STORE => sub ($, $v) {});

$p.VAR.a;
is $c, 0, 'a sunk raw private-method call inside a method does not FETCH';
$p.VAR.b;
is $c, 0, 'nor does a sunk raw public-method call';
$p.VAR.T;
is $c, 0, 'nor a sunk raw call at the top level';
my $x := $p.VAR.d;
is $c, 1, 'a plain method returning the Proxy FETCHes it once';
$p.VAR.d;
is $c, 2, 'also when the call is sunk';

my class C { method m() is rw { Proxy.new(FETCH => sub ($) { $c++; 1 }, STORE => sub ($, $v) {}) } }
C.m;
is $c, 2, 'a sunk is rw method call does not FETCH';

my class D { method n() { Proxy.new(FETCH => sub ($) { $c++; 1 }, STORE => sub ($, $v) {}) } }
D.n;
is $c, 3, 'a sunk plain method call FETCHes once';
my $v = D.n;
is $c, 4, 'an assigned plain method call FETCHes once';
D.new.n;
is $c, 5, 'and so does one on an instance';

my $e = 0;
my class SP is Proxy {
    method s() { self }
    method !S() is raw { self }
    method d() { self.VAR!S() }
    method e() { my $x := self; $x }
}
my $sp := SP.new(FETCH => sub ($) { $e++; 1 }, STORE => sub ($, $v) {});
my $rs := $sp.VAR.s;
is "$e {$rs.VAR.^name}", '0 SP', 'a method ending in a bare self hands back the Proxy object';
my $rd := $sp.VAR.d;
is $e, 1, 'a raw call result returned by a plain method is FETCHed';
my $re := $sp.VAR.e;
is $e, 2, 'so is a Proxy bound to a lexical and returned';
