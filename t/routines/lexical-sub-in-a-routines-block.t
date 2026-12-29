use MONKEY-SEE-NO-EVAL;
use Test;

# A `my sub` declared in a nested block of a routine (#25159) is lexical to that
# block: it is neither registered on each pass nor seen by other routines.

plan 27;

sub t1() { my $k = 0; my $s = 0; while $k < 5 { my sub kp() { 7 }; $s += kp(); $k++ }; $s }
is (t1(), t1(),).map(*.gist).join, '3535', 'a while body';
sub t2($n) { my @r; for ^$n -> $i { my sub kp($x) { $x * 2 }; @r.push: kp($i) }; @r }
is (t2(3), t2(2),).map(*.gist).join, '[0 2 4][0 2]', 'a pointy body, with a parameter';
sub t3($n) { my @r; for ^$n -> $i { my sub kp() { $i * 2 }; @r.push: kp() }; @r }
is (t3(3),).map(*.gist).join, '[0 2 4]', 'one that reads the loop\'s variable';
sub t4() { my @c; for ^3 -> $i { my sub kp() { 5 }; @c.push: { kp() + $i } }; @c.map({ $_() }).List }
is (t4(),).map(*.gist).join, '(5 6 7)', 'one a closure keeps';
sub h() { 'unit' }
sub f() { h() }
sub t5() { if 1 { my sub h() { 'block' }; return f() ~ h() } }
is (t5(), h(),).map(*.gist).join, 'unitblockunit', 'a unit routine keeps its own sub of that name';
sub t6() { my sub h() { 'routine' }; my $r = h(); if 1 { my sub h() { 'block' }; $r ~= h() }; $r ~ h() }
is (t6(), t6(),).map(*.gist).join, 'routineblockroutineroutineblockroutine', 'one that hides the routine\'s own';
sub t7() { my $x = 3; my sub g() { $x }; my $c; if 1 { my sub kp() { g() + 1 }; $c = { kp() } }; $c }
my $c7 = t7(); is ($c7(), t7()(),).map(*.gist).join, '44', 'one that calls a capturing sub, from an escaped closure';
sub t8() { my $y = 1; { my sub kp() { $y++ }; kp(); kp() }; $y }
is (t8(), t8(),).map(*.gist).join, '33', 'one that writes an outer variable';
sub t9($n) { my $r = 0; if $n { my sub kp($d) { $d ?? 1 + kp($d - 1) !! t9(0) }; $r = kp($n) }; $r }
is (t9(4), t9(0),).map(*.gist).join, '40', 'a recursive one that calls its routine';
sub t10() { my @s; for ^2 { my sub kp() { state $n = 0; ++$n }; @s.push: kp(), kp() }; @s }
is (t10(),).map(*.gist).join, '[1 2 1 2]', 'one with a state variable';
sub t11() { my $r; { my sub kp() { 'a' }; $r = &kp }; $r() }
is (t11(),).map(*.gist).join, 'a', 'one read as &name';
sub t12() { my @r; for ^2 { my sub kp(:$n = 4) { $n }; @r.push: kp(), kp(n => 1) }; @r }
is (t12(),).map(*.gist).join, '[4 1 4 1]', 'a named parameter';
sub t13() { my $r = ''; for 1, 2 { when 1 { my sub kp() { 'one' }; $r ~= kp() }; when 2 { my sub kp() { 'two' }; $r ~= kp() } }; $r }
is (t13(), t13(),).map(*.gist).join, 'onetwoonetwo', 'one name in two when blocks';
class K { has $.v = 2; method m() { my $s = 0; for ^3 { my sub kp($o) { $o.v }; $s += kp(self) }; $s }; method n() { if 1 { my sub kp() { self.v }; kp() } } }
is (K.new.m, K.new.n,).map(*.gist).join, '62', 'in a method';
sub t14() { for ^2 { my sub kp() { return 3 }; my $z = kp(); return $z + 1 if $_ } }
is (t14(),).map(*.gist).join, '4', 'a return in it leaves only it';
sub t15() { my @r; for ^2 { my sub a() { 'a' ~ b() }; my sub b() { 'b' }; @r.push: a() }; @r }
is (t15(),).map(*.gist).join, '[ab ab]', 'siblings';
sub t16() { if 1 { my sub kp() { 'k' }; EVAL 'kp()' } }
is (t16(),).map(*.gist).join, 'k', 'EVAL sees it';
sub t17() { my $x = 'o'; if 1 { my $x = 'i'; my sub kp() { $x }; return kp() } }
is (t17(),).map(*.gist).join, 'i', 'one that reads a shadowing variable';
sub t18() { if 1 { my regex dd { \d+ }; my sub kp($s) { ~($s ~~ /<dd>/) }; kp('ab12') } }
is (t18(),).map(*.gist).join, '12', 'one that uses a rule of the block';
sub t19() { try { my sub kp() { die 'x' }; kp(); CATCH { default { return .message } } } }
is (t19(),).map(*.gist).join, 'x', 'one that dies in a try';
sub t21() { my @p = (^4).map: -> $i { start { my sub kp($x) { $x + 1 }; kp($i) } }; await @p }
is (t21(),).map(*.gist).join, '(1 2 3 4)', 'in a start block';
sub t22() { my $o = 0; loop (my $i = 0; $i < 3; $i++) { my sub kp(Int $x is copy) { $x += 1; $x }; $o += kp($i) }; $o }
is (t22(), t22(),).map(*.gist).join, '66', 'an is copy parameter in a loop';
sub t23() { my $out = ''; { my sub kp() { LEAVE $out ~= 'L'; 'x' }; $out ~= kp() }; $out }
is (t23(),).map(*.gist).join, 'Lx', 'one with a LEAVE';
sub t24() { if 1 { my sub kp(*@a) { @a.elems }; my @z = 1, 2; kp(|@z, 3) } }
is (t24(),).map(*.gist).join, '3', 'a slurpy one';
sub t25() { my $r = ''; if 1 { sub kp() { 'plain' }; $r = kp() }; $r }
is (t25(), t25(),).map(*.gist).join, 'plainplain', 'without my';
sub t26($d) { my $r = "$d"; if $d { my sub kp() { t26($d - 1) }; $r ~= kp() }; $r }
is (t26(3),).map(*.gist).join, '3210', 'one that calls its routine';
sub t27() { my @s = 3, 1, 2; if 1 { my sub by($a, $b) { $b <=> $a }; @s = @s.sort(&by) }; @s }
is (t27(),).map(*.gist).join, '[3 2 1]', 'one passed to sort';
