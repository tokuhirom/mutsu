use Test;

plan 41;

# `my \z = $p`: the term stands for the variable's container, on every call.
sub message(&code) { try code(); $! ?? $!.message !! 'lived' }

sub read($p) { my \z = $p; z + 1 }
is (^300).map({ read($_) }).sum, 45150, 'the term reads the parameter';

sub bound($p) { my \z := $p; z + 1 }
is (^300).map({ bound($_) }).sum, 45150, 'also with :=';

sub same($p) { my \z = $p; z =:= $p }
is (^300).grep({ same($_) }).elems, 300, 'and is the same container';

sub store($p) { my \z = $p; z = 9; z }
ok (^300).map({ message({ store(3) }) }).unique.join('|') ne 'lived', 'a parameter refuses a store through it';

sub step($p) { my \z = $p; z++; z }
ok (^300).map({ message({ step(3) }) }).unique.join('|') ne 'lived', 'and a step';

sub copy($p is copy) { my \z = $p; z = 4; z++; $p }
is (^300).map({ copy(3) }).unique.join('|'), '5', 'an `is copy` parameter takes both';

sub own($v) { my $w = $v; my \z = $w; z += 2; $w = z * 2; z ~ '/' ~ $w }
is (^300).map({ own(3) }).unique.join('|'), '10/10', 'a variable of the sub';

sub rw($p is rw) { my \z = $p; z = 4; $p }
my $target = 1;
is (^300).map({ $target = 1; rw($target) ~ $target }).unique.join('|'), '44', 'the variable of the caller';

sub follows($v) { my $w = $v; my \z = $w; $w = 8; z }
is (^300).map({ follows(3) }).unique.join('|'), '8', 'the term follows the variable';

sub alias-of-term($v) { my $w = $v; my \z = $w; my $y := z; $y = 6; $w ~ z }
is (^300).map({ alias-of-term(3) }).unique.join('|'), '66', 'a variable bound to the term';

sub term-of-term($v) { my $w = $v; my \z = $w; my \y = z; y = 6; $w ~ z }
is (^300).map({ term-of-term(3) }).unique.join('|'), '66', 'a term of the term';

sub term-of-value($p) { my \z = 5; my \y = z; y + $p }
is (^300).map({ term-of-value(3) }).unique.join('|'), '8', 'a term of a value';

sub inner() { my $w = 1; my \z = $w; z = 2; $w }
sub outer($p) { my \z = $p; inner() ~ z ~ (message({ z = 1 }) ne 'lived') }
is (^300).map({ outer(3) }).unique.join('|'), '23True', 'a callee with a term of the name has its own';

sub loop-term($p) { my @r; for ^5 -> $i { my $w = $i * $p; my \z = $w; z++; @r.push($w) }; @r.join(',') }
is (^50).map({ loop-term(2) }).unique.join('|'), '1,3,5,7,9', 'a new one on every turn of a loop';

sub either($p, $q) { my $w = 1; if $q { my \z = $w; z = 7 } else { my \z = $p; return message({ z = 7 }) ne 'lived' }; $w }
is (^50).map({ either(3, $_ %% 2) }).unique.join('|'), '7|True', 'two terms of the name in a sub';

sub captured($p) { my \z = $p; my &f = { z + 1 }; f() }
is (^300).map({ captured($_) }).sum, 45150, 'a closure reads the term';

sub captured-store($v) { my $w = $v; my \z = $w; my &f = { z = 2 }; f(); $w }
is (^300).map({ captured-store(3) }).unique.join('|'), '2', 'and stores through it';

sub to-rw($x is rw) { $x++ }
sub pass-on($v) { my $w = $v; my \z = $w; to-rw(z); $w }
is (^300).map({ pass-on(3) }).unique.join('|'), '4', 'an `is rw` parameter takes it';
sub pass-on-readonly($p) { my \z = $p; to-rw(z) }
ok message({ pass-on-readonly(3) }).contains('writable container'), 'but not that of a parameter';

sub push-on(@p) { my \z = @p; z.push(3); z[0] = 9; @p.join }
is (^300).map({ push-on([1, 2]) }).unique.join('|'), '923', 'an array';

sub scalar-array($p) { my \z = $p; z.push(3); (z, 1).flat.elems ~ $p.elems }
is (^300).map({ scalar-array([1, 2]) }).unique.join('|'), '23', 'an array in a scalar stays one item';

sub type-object($p) { my \z = $p; z.^name }
is (^300).map({ type-object(Int) }).unique.join('|'), 'Int', 'a type object';

sub evaluated($p) { my \z = $p; EVAL 'z + 1' }
is evaluated(3), 4, 'EVAL finds the term';

class C { has $.v is rw = 1; method m($p) { my \z = $p; z + 1 }; method own() { my \z = $!v; z = 5; $!v } }
is (^300).map({ C.m($_) }).sum ~ C.new.own, '451505', 'a parameter and an attribute of a method';

# The same for every expression that answers the variable itself, and not for
# one that answers a value.
sub paren($v) { my $w = $v; my \z = ($w); $w = 9; z }
is (^50).map({ paren(1) }).unique.join('|'), '9', 'a variable in parentheses';
sub chosen($v) { my $w = $v; my \z = $v ?? $w !! 3; $w = 9; z }
is (^50).map({ chosen(1) }).unique.join('|'), '9', 'a variable chosen by a ternary';
sub assigned($v) { my $w; my \z = $w = $v; $w = 9; z }
is (^50).map({ assigned(1) }).unique.join('|'), '9', 'an assignment';
sub added($v) { my $w = $v; my \z = $w += 1; $w = 9; z }
is (^50).map({ added(1) }).unique.join('|'), '9', 'a compound assignment';
sub or-else($v) { my $w = $v; my \z = $w || 3; $w = 9; z }
is (^50).map({ or-else(1) }).unique.join('|'), '9', 'the left side of ||';
sub and-then($v) { my $w = $v; my \z = $v && $w; $w = 9; z }
is (^50).map({ and-then(1) }).unique.join('|'), '9', 'the right side of &&';
sub defined-or($v) { my $w = $v; my \z = $w // 3; $w = 9; z }
is (^50).map({ defined-or(1) }).unique.join('|'), '9', 'the left side of //';
sub done($v) { my $w = $v; my \z = do { $w }; $w = 9; z }
is (^50).map({ done(1) }).unique.join('|'), '9', 'the answer of a do block';
sub stepped($v) { my $w = $v; my \z = $w++; $w = 9; z }
is (^50).map({ stepped(1) }).unique.join('|'), '1', 'but a postfix ++ answers the old value';
sub computed($v) { my $w = $v; my \z = $w + 1; $w = 9; z }
is (^50).map({ computed(1) }).unique.join('|'), '2', 'and an operator a new one';
sub element(@a) { my \z = @a[0]; @a[0] = 9; z }
is (^50).map({ element([1, 2]) }).unique.join('|'), '9', 'an element of an array';
sub value-of(%h) { my \z = %h<a>; %h<a> = 9; z }
is (^50).map({ value-of(%(a => 1)) }).unique.join('|'), '9', 'a value of a hash';
sub topics(@a) { my $s = 0; for @a { my \z = $_; $s += z }; $s }
is (^50).map({ topics([1, 2]) }).unique.join('|'), '3', 'the topic of a loop';

sub same-rw($x is rw) is rw { $x }
sub from-call($v) { my $w = $v; my \z = same-rw($w); $w = 9; z }
is (^50).map({ from-call(1) }).unique.join('|'), '9', 'the answer of an `is rw` sub';
sub named-rw(:$x! is rw) is rw { $x }
sub from-named($v) { my $w = $v; my \z = named-rw(x => $w); $w = 9; z }
is (^50).map({ from-named(1) }).unique.join('|'), '9', 'also of a named parameter';
class Rw { method same($x is rw) is rw { $x } }
sub from-method($v) { my $w = $v; my \z = Rw.same($w); $w = 9; z }
is (^50).map({ from-method(1) }).unique.join('|'), '9', 'and of a method';
sub no-rw($x) { $x }
sub from-value($v) { my $w = $v; my \z = no-rw($w); $w = 9; z }
is (^50).map({ from-value(1) }).unique.join('|'), '1', 'but not of a sub that answers a value';
