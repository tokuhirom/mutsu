use v6;
use MONKEY-SEE-NO-EVAL;
use Test;
use lib $?FILE.IO.parent(3).child('lib');
use ClosureCallees;

# A closure that hands a variable of its own, or a captured one, to a routine or
# a code value: the callee gets the variable, not its value, and nothing of the
# closure's frame shows in the caller's variables of the same name.
# Each answer is taken several times: later calls take other paths.

my &rinc = -> $v is rw { $v++; $v };
my &rplain = -> $v { $v };
sub return-it($v) { return $v if $v; 0 }

sub answer(&c) {
    my $a = '';
    for ^4 {
        my $r = try c();
        $a = $r.defined ?? ~$r !! $! ?? 'dies' !! 'undef';
    }
    $a
}

is answer({ my $f = -> $x { my $u = $x + 1; inc($u); $u }; $f(1) ~ $f(2) }), '34';
is answer({ my $f = -> $x { my $u = $x + 1; rinc($u); $u }; $f(1) }), '3';
is answer({ my $f = -> $x { my $u = $x + 1; raw($u); $u }; $f(1) }), '9';
is answer({ my $f = -> $x { inc($x) }; $f(1) }), 'dies';
is answer({ my $f = -> $x { rinc($x) }; $f(1) }), 'dies';
is answer({ my $f = -> $x is copy { rinc($x); inc($x); $x }; $f(1) }), '3';
is answer({ my $f = -> $x is rw { rinc($x); inc($x); $x }; my $q = 3; $f($q); $q }), '5';
is answer({ my $o = 5; my $f = -> { rinc($o); inc($o) }; $f(); $o }), '7';
is answer({ my $o = 5; my $f = -> &g { g($o) }; $f(&rinc); $f(&inc); $o }), '7';
is answer({ my $f = -> &g, $x { g($x) }; $f(&rinc, 4) }), 'dies';
is answer({ my $f = -> &g, $x is copy { g($x); $x }; $f(&rinc, 4) }), '5';
is answer({ my $f = -> &g { my $o = 1; g($o); $o }; $f(&rinc) }), '2';
is answer({ my $o = 5; my @r = (&inc, &plain, &rinc).map(-> &g { g($o) }); "@r[] $o" }), '6 6 7 7';
is answer({ my $o = 5; my @r = (&inc, &plain, &rinc, &raw).kv.map(-> $i, &g { g($o) + $i }); "@r[] $o" }), '6 7 9 12 9';
is answer({ my @r = (&plain, &rplain).map(-> &g { my $u = 3; g($u) }); "@r[]" }), '3 3';
is answer({ [1, 2, 3].map(-> $i { my $u = $i * 2; inc($u); $u }).join(',') }), '3,5,7';
is answer({ my $o = 1; [1, 2, 3].map(-> $i { my $u = $i * 2; rinc($u); rinc($o); $u + $o }).join(',') }), '5,8,11';
is answer({ my $f = -> $x { my $u; raw($u); $u }; $f(1) }), '9';
is answer({ my $f = -> $x { my @u = $x, 2; plain(@u); @u.push(3); plain(@u).join }; $f(1) }), '123';
is answer({ my $f = -> $x { my Int $u = $x; inc($u); $u }; $f(1) }), '2';
is answer({ my $f = -> $x { my $u = $x; (sub { $u++ })(); plain($u) }; $f(1) }), '2';
is answer({ my &f; &f = -> $n { my $u = $n; $n > 0 ?? f($n - 1) + plain($u) !! plain($u) }; f(5) }), '15';
is answer({ my $o = 7; my $f = -> $x { my $o = $x; rinc($o); plain($o) }; "{$f(1)} $o" }), '2 7';
is answer({ my $f = -> $x { my $u = $x; named($u, k => $u) }; $f(1) ~ $f('b') }), '1:1:3b:b:3';
is answer({ my $c = 4; my $f = -> $x { my $u = $x; named($u, k => $c, l => $u) }; $f(1) }), '1:4:2';
is answer({ my $c = 4; my $f = -> $x { named($x, :$c, :k($c)) }; $f(1) }), 'dies';
is answer({ my $k = 4; my $f = -> $x { named($x, :$k) }; $f(1) }), '1:4:3';
is answer({ my $f = -> $x { my $k = $x; named-rw(:$k); $k }; $f(1) }), '2';
is answer({ my $k = 4; my $f = -> $x { named-rw(:$k); $k + $x }; "{$f(1)} {$f(1)} $k" }), '6 7 6';
is answer({ my $f = -> $k { named-rw(:$k) }; $f(1) }), 'dies';
is answer({ my $f = -> $x { my $u = $x; many($u, k => $x) }; $f(1) ~ $f('b') }), 'int11strbb';
is answer({ my @l = 1, 'b', 3; @l.map(-> $x { my $u = $x; many($u) }).join(' ') }), 'int1 strb int3';
is answer({ my $f = -> $x { term-sub() ~ $x }; $f(1) }), 'term1';
is answer({ my $f = -> $x { term-sub ~ $x }; $f(1) }), 'dies';
is answer({ my $f = -> $x { my $u = $x; $u joined 2 }; $f(1) ~ $f(3) }), '1+23+2';
is answer({ $_ = 'outer'; my $f = -> $x { my $u = $x; callers-topic() ~ plain($u) }; $f(1) }), 'undef1';
is answer({ (1, 2).map({ my $u = $_; callers-topic() ~ plain($u) }).join(' ') }), 'dies';
is answer({ my $f = -> $x { my $v = [+] (1, 2, $x); plain($v) }; $f(4) }), '7';
is answer({ my $f = -> +@a { my $v = [+] @a.map(-> $q { $q * 2 }); $v - 1 }; $f(4, 5) }), '17';
is answer({ my $f = -> +@a { my $n = 0; my $v = [~] @a.map(-> $q { $n++; $q }); "$v $n" }; $f(4, 5) }), '45 2';
is answer({ my $f = -> $x { my $v = [max] $x, 3; [min] $v, 9 }; $f(4) ~ $f(20) ~ $f(1) }), '493';
is answer({ my $f = -> $x { my $v = [\+] 1, 2, $x; plain($v).join('-') }; $f(4) }), '1-3-7';
is answer({ my $f = -> $x { my $u = $x; plain($u) if $x > 1; return-it($u) }; $f(1) ~ $f(2) }), '12';
is answer({ my $f = -> $x { my $u = $x; my $g = -> { $u++; plain($u) }; $g(); $u }; $f(1) ~ $f(2) }), '23';
is answer({ my $f = -> $x { my $u = $x; for 1..3 { inc($u) }; $u }; $f(1) ~ $f(2) }), '45';
is answer({ my $f = -> $x { my $u = $x; EVAL('$u') ~ plain($u) }; $f(1) ~ $f(2) }), '1122';
is answer({ my $f = -> $x { my $u = $x; my $r := $u; $r = 8; plain($u) }; $f(4) }), '8';
is answer({ my $f = -> $x { my $u = $x; \($u)[0]++; plain($u) }; $f(4) }), '5';
is answer({ my $f = -> $x { my $u = $x; my $p = :$u; $p.value = 6; plain($u) }; $f(4) }), '6';
is answer({ my $s = 0; my $f = -> $x { my $u = $x; $s += plain($u); named('a', k => $s) }; $f(1) ~ $f(2) ~ $s }), 'a:1:3a:3:33';

# Closures a module made, whose names mean the module's own things.
my $offset = 1;
my @table = 7, 8;
sub helper($v, :$k) { 'program' }
for ^3 -> $round {
    my @made = closures();
    is @made[0](5), 'module:106:10 20', "a private sub and array ($round)";
    is @made[1](5), 106, "a variable changed by a callee ($round)";
    is @made[2](5), 105, "a sum over a map ($round)";
    is @made[3](&inc, 5), '6 module:106:', "a callee passed in ($round)";
}
{
    my $u = 50;
    my $v = 70;
    is closures()[^3].map(-> &c { my $u = 2; c($u) ~ $u }).join('|'),
        'module:103:10 202|1032|1022', 'called from a block with the same names';
    is "$u $v", '50 70', 'which keep their values';
}

done-testing;
