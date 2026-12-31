use Test;

plan 29;

# A `my sub` without parameters, called from the routine that declares it.
sub reads($x) { my $f = $x; my sub inner() { $f }; my @r; for ^3 { @r.push: inner(); $f++ }; @r.join(',') }
is reads(1), '1,2,3', 'reads the variable of its routine';
is reads(5), '5,6,7', '... of this call';
sub writes() { my $f = 0; my sub inner() { $f++; 'x' }; inner() for ^4; $f }
is writes(), 4, 'writes it';
is writes(), 4, '... in a new call too';
sub iteration() { my @r; for 1..3 -> $i { my sub inner() { $i * 10 }; @r.push: inner() for ^2 }; @r.join(',') }
is iteration(), '10,10,20,20,30,30', 'reads the parameter of the iteration that declares it';
sub block-variable() { my @r; for ^3 { my $v = $_ * 2; my sub inner() { $v += 1; $v }; inner(); @r.push: inner() }; @r.join(',') }
is block-variable(), '2,4,6', 'a variable of the block';
sub recursive($n) { my $mine = $n; my sub inner() { $mine }; $n ?? inner() ~ recursive($n - 1) ~ inner() !! inner() }
is recursive(3), '3210123', 'each activation has its own';
sub calls-outer($n) { my $c = 0; my sub inner() { $c++; $c < $n ?? inner() !! "end $c" }; inner() }
is calls-outer(50), 'end 50', 'calls itself';
sub siblings() { my $s = ''; my sub a() { $s ~= 'a'; b() }; my sub b() { $s ~= 'b' }; a(); a(); $s }
is siblings(), 'abab', 'calls a sibling';
sub deeper() { my $v = 1; my sub one() { my $w = 10; my sub two() { $v + $w }; two() + two() }; one() for ^2; one() }
is deeper(), 22, 'a sub in the sub';
sub escapes($x) { my $v = $x; my sub inner() { $v++ }; -> { inner() } }
my &first = escapes(10); my &second = escapes(20);
is (first(), second(), first(), second()).join(','), '10,20,11,21', 'called from a closure after its routine returned';
sub handed-out($x) { my $v = $x; my sub inner() { $v }; &inner }
my &p = handed-out(1); my &q = handed-out(2);
is p() ~ q() ~ p(), '121', 'handed out as a value';
sub typed() { my $f = 0; my sub inner(--> Bool) { !($f = 1) }; my $z; $z = inner() for ^3; $z }
is typed(), False, 'a return type';
sub mistyped() { my sub inner(--> Int) { 'text' }; inner() }
throws-like { mistyped() }, X::TypeCheck::Return, 'a value that has another type';
sub returning($x) { my sub inner() { return 'early' if $x; 'late' }; inner() ~ inner() }
is returning(True), 'earlyearly', '`return` leaves the inner sub';
is returning(False), 'latelate', '... or it is not reached';
sub dying() { my sub inner() { die 'inside' }; try inner(); $!.message }
is dying(), 'inside', 'an exception';
sub too-many() { my sub inner() { 1 }; my @a = 1, 2; inner(|@a) }
throws-like { too-many() }, X::AdHoc, 'arguments that it does not take';
is (sub { my @none; my sub inner() { 'ok' }; inner(|@none) })(), 'ok', 'an empty list of arguments';
sub stateful() { my sub inner() { state $n = 0; ++$n }; inner(); inner(); inner() }
is stateful(), 3, 'a `state` variable';
is stateful(), 3, '... starts anew with each clone';
sub dynamic() { my $*d = 1; my sub inner() { $*d }; my $a = inner(); { my $*d = 2; $a ~= inner() }; $a }
is dynamic(), '12', 'a dynamic variable of the caller';
sub topic() { my sub inner() { $_ // 'none' }; my @r; for 1..2 { @r.push: inner() }; @r.join(',') }
is topic(), 'none,none', 'the topic is its own';
sub named() { my sub inner() { &?ROUTINE.name }; inner() ~ inner() }
is named(), 'innerinner', '`&?ROUTINE`';
sub frame() { my sub inner() { callframe(0).code.name }; inner(); inner() }
is frame(), 'inner', '`callframe`';
sub leaving() { my @l; my sub inner() { LEAVE @l.push: 'left'; @l.push: 'in' }; inner(); inner(); @l.join(',') }
is leaving(), 'in,left,in,left', '`LEAVE`';
class C { has $.n = 5; method m() { my $z = 0; my sub inner() { $z += self.n; $z += $!n }; inner() for ^3; $z } }
is C.new.m, 30, 'reads `self` and an attribute of the method around it';
is (^4).map(-> $i { start { my $t = 0; for ^50 { $t += (sub { my $v = $i; my sub inner() { $v }; inner() + inner() })() }; $t } }).map({ await $_ }).join(','), '0,100,200,300', 'on threads';
sub shadowed() { my $f = 'outer'; my sub inner() { $f }; my $r = ''; { my $f = 'block'; $r ~= inner(); $r ~= $f }; $r }
is shadowed(), 'outerblock', 'a caller\'s variable of the same name is not read';
