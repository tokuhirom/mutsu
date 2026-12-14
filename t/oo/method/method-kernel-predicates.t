use Test;

# A slot-frame method whose body is a predicate over its receiver's
# attributes -- `.defined`, `!`, a numeric or string comparison, `&&`, `||`
# or a ternary -- runs as a method kernel. Whatever the kernel cannot answer
# exactly (a value that is not a plain number, string, Bool or built-in
# undefined value) must come out as the ordinary call computes it, and an
# attribute store must be seen by the next call.

plan 32;

class D { method defined { True } }

class F {
    has Str $.text is rw;
    has $.n is rw = 3;
    has $.m is rw = 1;
    has Bool $.flag is rw = False;
    has $.obj is rw;
    method undefined () { !$!text.defined }
    method truthy () { $!text.defined && $!text ne "0" && $!text ne "" }
    method zero () { $!n == 0 }
    method either () { $!n == 0 || $!m > 3 }
    method both () { $!n && $!m }
    method abs-n () { $!n > 0 ?? $!n !! -$!n }
    method off () { !$!flag }
    method not-text () { !$!text }
    method same () { $!n == $!n }
    method differs () { $!n != $!n }
    method has-obj () { $!obj.defined }
    method is-abc () { $!text eq "abc" }
}

my $f = F.new(text => "abc");
my @r;
# Warm every site well past the plan and kernel thresholds.
for ^300 { @r.push: ($f.undefined, $f.truthy, $f.zero, $f.either, $f.both, $f.abs-n) }
is-deeply @r[*-1], (False, True, False, False, 1, 3), 'hot predicates';

$f.text = Str;
is-deeply $f.undefined, True, 'an unset Str attribute is undefined';
is-deeply $f.truthy, False, '&& stops at the first false operand';
is-deeply $f.not-text, True, '! of a type object';
$f.text = "0";
is-deeply $f.truthy, False, 'ne "0" answers after .defined';
is-deeply $f.not-text, False, 'the string "0" is true';
$f.text = "";
is-deeply $f.truthy, False, 'the empty string';
is-deeply $f.not-text, True, '! of the empty string';
$f.text = "abc";
is-deeply $f.is-abc, True, 'eq on two strings';

$f.n = 0;
is-deeply $f.zero, True, 'an attribute store is seen';
is-deeply $f.both, 0, '&& returns its false left operand itself';
is-deeply $f.either, True, '|| stops at a true left operand';
$f.n = 5;
is-deeply $f.either, False, '|| of two false comparisons';
$f.m = 7;
is-deeply $f.either, True, '|| takes its right operand';
is-deeply $f.both, 7, '&& returns its right operand';

$f.n = 0e0;
is-deeply $f.zero, True, 'a Num compares with an Int';
$f.n = "0";
is-deeply $f.zero, True, 'a Str attribute numifies';
$f.n = 0.0;
is-deeply $f.zero, True, 'a Rat attribute compares';
$f.n = 1/3;
is-deeply $f.zero, False, 'a nonzero Rat';

$f.n = -4;
is-deeply $f.abs-n, 4, 'the ternary takes its else arm';
$f.n = -2.5e0;
is-deeply $f.abs-n, 2.5e0, 'negating a Num';
$f.n = -9223372036854775808;
is-deeply $f.abs-n, 9223372036854775808, 'negating the smallest Int widens';
$f.n = 6;
is-deeply $f.abs-n, 6, 'the ternary takes its then arm';

$f.n = NaN;
is-deeply $f.same, False, 'NaN == NaN is false';
is-deeply $f.differs, True, 'NaN != NaN is true';

is-deeply $f.off, True, '! of a False attribute';
$f.flag = True;
is-deeply $f.off, False, '! of a True attribute';

is-deeply $f.has-obj, False, 'an unset untyped attribute';
$f.obj = D;
is-deeply $f.has-obj, True, "a user type object's own defined";
$f.obj = 42;
is-deeply $f.has-obj, True, 'a defined Int';

my class Sub is F { method zero () { "sub" } }
my $s = Sub.new(text => "x");
is-deeply $s.zero, "sub", 'a subclass override is not the parent kernel';
is-deeply $s.undefined, False, 'an inherited predicate on a subclass';
