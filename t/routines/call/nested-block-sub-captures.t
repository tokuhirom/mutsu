use Test;

# A `my sub` in a block of a routine (a loop body, a branch) that uses variables
# of that block or of the routine: each entry of the block has its own (#23855).
# Every method runs twice, since the declaration is settled on the first run.

plan 34;

class A { has $.z = 100;
    method a($n) { my $s = 0; for ^$n { my sub k() returns Bool { $s++; False }; k(); k() }; $s }
    method b($n) { my @c; for ^$n -> $i { my $z = $i * 10; my sub k($q) { $z + $q }; @c.push: { k(1) }; $z++ }; @c.map({ $_() }).join(',') }
    method c($n) { my @c; for ^$n -> $i { my $z = $i; my sub k($q) { $z += $q; $z }; my sub j { k(5) }; @c.push: &j; j() }; @c.map({ $_() }).join(',') }
    method d($n) { my $r = ''; for ^$n -> $i { if $i %% 2 { my $e = "e$i"; my sub k { $e ~ $!z }; $r ~= k() } else { my sub k { "o$i" ~ self.z }; $r ~= k() } }; $r }
    method e($n) { return 1 if $n <= 0; my $r = 0; for ^2 -> $i { my $m = $n; my sub k { $m + $i }; my $x = self.e($n - 1); $r += k() + $x }; $r }
    method f($n) { my sub k { 'outer' }; my $r = k(); { my $v = 'in'; my sub k { $v }; $r ~= k() }; $r ~ k() }
    method g($n) { my @o; for ^$n -> $i { my @l = $i, ; my %h = a => $i; my sub k { @l.push($i); %h<a>++; @l.elems ~ %h<a> }; k(); @o.push: k() }; @o.join('|') }
    method h($n) { my $r; for ^$n -> $i { my $f = 0; my sub fact($q) { $f++; $q < 2 ?? 1 !! $q * fact($q - 1) }; $r = fact(5) ~ ':' ~ $f }; $r }
    method i($n) { my @o; for ^$n -> $i { my sub k($q = $i) { $q }; @o.push: k() }; @o.join }
    method l($n) { my @o; for ^$n -> $i { my $v = $i; my sub k { $v }; $v = 9 + $i; @o.push: k(); @o.push: (1,2).map({ k() + $_ }).join('+') }; @o.join(' ') }
    method m($n) { my @o; my $w = 1; while $w < 4 { my $v = $w; my sub set($x) { $v = $x }; set($w * 2); @o.push: $v; $w++ }; @o.join(' ') }
    method o($n) { my @p = (^3).map: -> $i { my $v = $i; my sub k { $v * 2 }; start { k() } }; await(@p).join(' ') }
    method p($n) { my @g; for ^3 -> $i { my $v = $i; my sub k { $v }; @g.push: gather { take k(); take k() + 1 } }; @g.map(*.join('-')).join(' ') }
    method q($n) { my $r = ''; for ^2 { my Int $c = 3; my sub k { $c-- > 0 ?? 'x' ~ k() !! 'end' }; $r ~= k() }; $r }
    method r($n) { my $r = ''; for ^2 { my sub k { return 'ret'; 1 }; $r ~= k(); sub x { k() ~ $r.chars }; $r ~= x() }; $r }
    method s($n) { my @o; for ^2 -> $i { my sub k { $i }; my sub k2 { k() + 1 }; { my sub k { 'n' ~ $i }; @o.push: k(), k2() }; @o.push: k() }; @o.join(' ') }
    method t($n) { my @o; given 5 { my sub k { $_ + $n }; @o.push: k() }; with 7 { my sub k { $_ - $n }; @o.push: k() }; try { my sub k { die 'boo' ~ $n }; k(); CATCH { default { @o.push: .message } } }; @o.join(' ') }
}
my $o = A.new;
is $o.a(3), '6', 'written from a loop body';
is $o.a(3), '6', 'written from a loop body, again';
is $o.b(3), '2,12,22', 'a closure per iteration keeps its own variable';
is $o.b(3), '2,12,22', 'a closure per iteration keeps its own variable, again';
is $o.c(3), '10,11,12', 'a sibling sub that escapes';
is $o.c(3), '10,11,12', 'a sibling sub that escapes, again';
is $o.d(3), 'e0100o1100e2100', 'two branches, each with its own, reading an attribute';
is $o.d(3), 'e0100o1100e2100', 'two branches, each with its own, reading an attribute, again';
is $o.e(3), '37', 'recursion of the routine';
is $o.e(3), '37', 'recursion of the routine, again';
is $o.f(3), 'outerinouter', 'an inner block shadows the sub of the routine';
is $o.f(3), 'outerinouter', 'an inner block shadows the sub of the routine, again';
is $o.g(3), '32|33|34', 'an array and a hash';
is $o.g(3), '32|33|34', 'an array and a hash, again';
is $o.h(3), '120:5', 'a recursive sub';
is $o.h(3), '120:5', 'a recursive sub, again';
is $o.i(3), '012', 'a default that reads the loop variable';
is $o.i(3), '012', 'a default that reads the loop variable, again';
is $o.l(3), '9 10+11 10 11+12 11 12+13', 'assigned after the declaration, and called from a map';
is $o.l(3), '9 10+11 10 11+12 11 12+13', 'assigned after the declaration, and called from a map, again';
is $o.m(3), '2 4 6', 'a while body';
is $o.m(3), '2 4 6', 'a while body, again';
is $o.o(3), '0 2 4', 'called from a thread';
is $o.o(3), '0 2 4', 'called from a thread, again';
is $o.p(3), '0-1 1-2 2-3', 'called from a gather';
is $o.p(3), '0-1 1-2 2-3', 'called from a gather, again';
is $o.q(3), 'xxxendxxxend', 'a typed variable';
is $o.q(3), 'xxxendxxxend', 'a typed variable, again';
is $o.r(3), 'retret3retret10', 'return, and a sibling';
is $o.r(3), 'retret3retret10', 'return, and a sibling, again';
is $o.s(3), 'n0 1 0 n1 2 1', 'an inner block shadows the sub of the block';
is $o.s(3), 'n0 1 0 n1 2 1', 'an inner block shadows the sub of the block, again';
is $o.t(3), '3 -3 boo3', 'given, with and try';
is $o.t(3), '3 -3 boo3', 'given, with and try, again';
