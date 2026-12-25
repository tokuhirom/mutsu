use Test;

# A specialized body calls another sub's specialized body on its own operands
# (#24087), and reads `substr` of a plain string without the general call.

plan 22;

my $loops = 600;

my sub is-letter(Str $c --> Bool:D) {
    return False if $c eq '';
    my $o = $c.ord;
    (0x41 <= $o <= 0x5A) || (0x61 <= $o <= 0x7A);
}
my sub letters(Str $s) {
    my int $n = 0;
    my int $i = 0;
    while $i < $s.chars {
        $n++ if is-letter($s.substr($i, 1));
        $i++;
    }
    $n;
}
my $r;
$r = letters('ab1<C zé') for ^$loops;
is $r, 4, 'a helper called from a loop';
is letters(''), 0, 'on an empty string';

# The callee stops in the middle, and its frame goes on.
my @seen;
my sub note-it(Int $x) {
    my $y = $x + 1;
    @seen.push($y) if $y %% 200;
    $y * 2;
}
my sub twice(Int $x) { my $a = note-it($x); $a + note-it($x + 1) }
$r = 0;
$r += twice($_) for ^$loops;
is $r, (^$loops).map({ ($_ + 1) * 2 + ($_ + 2) * 2 }).sum, 'a callee with an effect';
is @seen.join(' '), '200 200 400 400 600 600', 'whose effects happen once each';

# Arguments of another type than the settled one.
my sub show($v) { my $t = $v ~ '!'; $t }
my sub call-show($v) { my $q = show($v); $q.chars }
call-show('abc') for ^$loops;
is call-show('abc'), 4, 'a Str';
is call-show(12), 3, 'an Int instead';
is call-show((1, 2)), 4, 'a List instead';
is call-show(Any.new.defined), 5, 'a Bool instead';

# A type error in the callee's signature names the callee's parameter.
my sub want-int(Int $n) { $n + 1 }
my sub call-want($v) { my $q = want-int($v); $q }
call-want($_) for ^$loops;
throws-like { call-want('x') }, X::TypeCheck::Binding::Parameter, 'a bad argument dies';
is call-want(5), 6, 'and the next call works';

# Exceptions and returns.
my sub may-die(Int $n) { die "at $n" if $n == 77; $n }
my sub guard(Int $n) { my $q = may-die($n); $q + 1 }
$r = 0;
for ^$loops { $r += (try guard($_)) // 1000 }
is $r, (^$loops).map({ $_ == 77 ?? 1000 !! $_ + 1 }).sum, 'a callee that dies once';

# Recursion.
my sub down(Int $n) { return 0 if $n == 0; my $m = down($n - 1); $m + 1 }
down(20) for ^100;
is down(3000), 3000, 'a deep recursion';

# The argument is a copy, not the variable.
my sub bump($n is copy) { $n = $n + 1; $n }
my sub keep(Int $n) { my $m = $n; my $q = bump($m); "$m $q" }
$r = keep($_) for ^$loops;
is $r, "{$loops - 1} $loops", 'an is copy parameter leaves the variable alone';

# substr
my sub cut(Str $s, $from, $n) { my $t = $s.substr($from, $n); $t }
cut('hello', 1, 3) for ^$loops;
is cut('hello', 1, 3), 'ell', 'substr';
is cut('hello', 5, 1), '', 'substr at the end';
is cut('hello', 3, 99), 'lo', 'substr past the end';
is cut("e\x[301]x\r\ny", 1, 2), "x\r\n", 'substr counts graphemes';
ok cut('hello', 9, 1) ~~ Failure, 'substr from outside is a Failure';
is cut('hello', *-2, 1), 'l', 'substr with a WhateverCode';

# The last argument is a variable, and the callee changes.
my sub inc-rw($n is rw) { $n++; $n }
my sub through($v) { my $q = $v; my $got = inc-rw($q); "$q $got" }
$r = through($_) for ^$loops;
is $r, "$loops $loops", 'an is rw parameter binds the variable';
multi sub kind(Int $x) { "int $x" }
multi sub kind(Str $x) { "str $x" }
my sub ask($v) { my $q = $v; my $k = kind($q); $k }
$r = ask($_) for ^$loops;
is $r, "int {$loops - 1}", 'a multi';
is ask('a'), 'str a', 'and its other candidate';
