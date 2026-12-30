use Test;

plan 24;

# `my $z := $p` of a parameter: the alias reads the parameter and is as
# readonly as it is, on every call.
sub message(&code) { try code(); $! ?? $!.message !! 'lived' }
my $refused = 'Cannot assign to a readonly variable or a value';

sub read($p) { my $z := $p; $z + 1 }
is (^300).map({ read($_) }).sum, 45150, 'the alias reads the parameter';

sub same($p) { my $z := $p; $z =:= $p }
is (^300).grep({ same($_) }).elems, 300, 'and is the same container';

sub store($p) { my $z := $p; $z = 9; $z }
is (^300).map({ message({ store(3) }) }).unique.join('|'), $refused, 'assigning to it is refused';

sub step($p) { my $z := $p; $z++; $z }
ok (^300).map({ message({ step(3) }) }).unique.elems == 1 && message({ step(3) }) ne 'lived', 'so is stepping it';

sub op-assign($p) { my $z := $p; $z += 2; $z }
is message({ op-assign(3) }), $refused, 'and an operator assignment';

sub twice($p) { my $z := $p; my $y := $z; $y = 1 }
is message({ twice(3) }) , $refused, 'an alias of the alias is readonly too';

sub chain($p) { my $z := $p; my $y := $z; $y + $z + $p }
is (^300).map({ chain($_) }).sum, 134550, 'and reads the same value';

sub again($p) { my $z := $p; $z := 7; $z ~ $p }
is (^300).map({ again(3) }).unique.join('|'), '73', 'the alias can be bound again';

sub again-writable($p) { my $z := $p; my $w = 1; $z := $w; $z = 5; $w ~ $p }
is (^300).map({ again-writable(3) }).unique.join('|'), '53', 'also to a variable, which it then writes';

sub copy($p is copy) { my $z := $p; $z = 4; $p }
is (^300).map({ copy(3) }).unique.join('|'), '4', 'an alias of an `is copy` parameter writes it';

sub rw($p is rw) { my $z := $p; $z = 4; $p }
my $target = 1;
is (^300).map({ $target = 1; rw($target) ~ $target }).unique.join('|'), '44', 'and that of an `is rw` one the caller';

# The name is a caller's alias as well, and there it is readonly.
sub inner() { my $p = 1; my $z := $p; $z = 6; $p }
sub outer($p) { my $z := $p; inner() ~ $z ~ message({ $z = 1 }) }
is (^300).map({ outer(3) }).unique.join('|'), '63' ~ $refused, 'the mark stays with the frame that made it';

sub then-plain($p) { { my $z := $p; $z.succ.sink }; my $z = 2; $z = 8; $z }
is (^300).map({ then-plain(3) }).unique.join('|'), '8', 'a later variable of the name is writable';

sub loop-alias($p) { my $s = 0; for ^50 { my $z := $p; $s += $z }; $s }
is (^20).map({ loop-alias(2) }).unique.join('|'), '100', 'in a loop';

sub loop-both($p) { my $n = 0; for ^50 -> $i { my $w = $i; my $z := $i %% 2 ?? $w !! $p; $n += $z }; $n }
is (^20).map({ loop-both(1) }).unique.join('|'), '625', 'in a loop, of one or the other';

sub captured($p) { my $z := $p; my &f = { $z + 1 }; f() }
is (^300).map({ captured($_) }).sum, 45150, 'a closure reads the alias';

sub captured-store($p) { my $z := $p; my &f = { $z = 2 }; f() }
is message({ captured-store(3) }), $refused, 'and may not write it';

sub to-rw($x is rw) { $x++ }
sub pass-on($p) { my $z := $p; to-rw($z) }
ok message({ pass-on(3) }).contains('writable container'), 'an `is rw` parameter refuses it';

sub push-on($p) { my $z := $p; $z.push(3); $p.elems }
is (^300).map({ push-on([1, 2]) }).unique.join('|'), '3', 'an array behind the parameter';

sub recurse($p) { my $z := $p; $z ?? recurse($z - 1) + $z !! 0 }
is recurse(100), 5050, 'recursion';

sub typed(Int $p) { my $z := $p; $z + 1 }
is (^300).map({ typed($_) }).sum, 45150, 'a typed parameter';

sub type-object($p) { my $z := $p; $z.^name }
is (^300).map({ type-object(Int) }).unique.join('|'), 'Int', 'a type object';

sub evaluated($p) { my $z := $p; EVAL '$z + 1' }
is evaluated(3), 4, 'EVAL finds the alias';

class C { method m($p) { my $z := $p; $z + 1 }; method s($p) { my $z := $p; $z = 1 } }
is (^300).map({ C.m($_) }).sum ~ message({ C.s(3) }), '45150' ~ $refused, 'a parameter of a method';
