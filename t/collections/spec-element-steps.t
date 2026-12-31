use Test;

# `%h{$k}++` and `for @a { ...$_... }` in methods run often enough to be
# compiled (ADR-22989). Every routine is called 400 times from a loop.

plan 19;

class Steps {
    has %!h;
    has @!a = 1, 2, 3;
    has Int %!typed;
    has %.pub = a => 1;
    method hpost($k) { %!h{$k}++ }
    method hpre($k) { ++%!h{$k} }
    method hdown($k) { %!h{$k}-- }
    method hpredown($k) { --%!h{$k} }
    method apost($i) { @!a[$i]++ }
    method apre($i) { ++@!a[$i] }
    method typed($k) { %!typed{$k}++; %!typed{$k} }
    method get($k) { %!h{$k} }
    method set($k, $v) { %!h{$k} = $v }
    method a() { @!a.join(',') }
    method count(@words) { my %c; %c{$_}++ for @words; %c.sort.map({ .key ~ .value }).join(' ') }
    method slots($n) { my @s = 0 xx 3; for ^$n -> $i { @s[$i % 3]++ }; @s.join(',') }
    method after-store($k) { my $was = %!h{$k}; %!h{$k}++; %!h{$k} - $was }
    method clear() { %!h = () }
}

my $s = Steps.new;
my $last;
$last = $s.hpost('x') for ^400;
is $last, 399, 'the value of %!h{$k}++ is the old one';
is $s.get('x'), 400, 'and the entry is stepped';
$last = $s.hpre('x') for ^400;
is $last, 800, 'the value of ++%!h{$k} is the new one';
$last = $s.hdown('x') for ^400;
is $last, 401, 'the value of %!h{$k}-- is the old one';
$last = $s.hpredown('x') for ^400;
is $last, 0, 'the value of --%!h{$k} is the new one';
$last = $s.hpost(7) for ^400;
is $s.get('7'), 400, 'an Int key';
$s.clear;
is $s.hpost('new'), 0, 'an absent entry counts from 0';
is $s.get('new'), 1, 'and is made';
$s.set('n', 1.5);
$s.hpost('n');
is $s.get('n'), 2.5, 'a Rat entry';
$s.set('s', 'az');
$s.hpost('s');
is $s.get('s'), 'ba', 'a Str entry';
$s.set('big', 9223372036854775807);
$s.hpost('big');
is $s.get('big'), 9223372036854775808, 'an entry that outgrows a machine word';
$last = $s.apost(1) for ^400;
is $last, 401, 'the value of @!a[$i]++ is the old one';
$last = $s.apre(0) for ^400;
is $last, 401, 'the value of ++@!a[$i] is the new one';
is $s.a, '401,402,3', 'the elements are stepped';
$s.apost(5);
is $s.a, '401,402,3,,,1', 'a step past the end';
$last = $s.typed('k') for ^400;
is $last, 400, 'a typed hash';
$last = $s.count(<b a b c b>) for ^400;
is $last, 'a1 b3 c1', 'a hash of the method, stepped in a loop';
$last = $s.slots(7) for ^400;
is $last, '3,2,2', 'an array of the method, stepped in a loop';
$s.set('z', 5);
$last = $s.after-store('z') for ^400;
is $last, 1, 'a read after the step sees it';
