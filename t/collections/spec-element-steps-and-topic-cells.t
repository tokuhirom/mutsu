use Test;

# `%h{$k}++` and `for @a { ...$_... }` in methods run often enough to be
# compiled (ADR-22989). Every routine is called 400 times from a loop.

plan 32;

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

class Topic {
    has @!l = 1, 2, 3;
    has $!n = 0;
    method one($x) { $x + 1 }
    method up($x is rw) { $x++ }
    method raw(\x) { x = 9 }
    method put($i, $v) { @!l[$i] = $v; 0 }
    method sum(@a) { my $s = 0; for @a { $s += self.one($_) }; $s }
    method bump(@a) { for @a { self.up($_) }; @a.join(',') }
    method both(@a) { my $s = 0; for @a { $s += self.one($_); self.up($_); $s += $_ }; $s }
    method nine(@a) { for @a { self.raw($_) }; @a.join(',') }
    method own() { my $s = 0; for @!l { self.put(0, 50); $s += self.one($_) }; $s }
    method late() { my @r; for @!l { self.put(1, 70); @r.push(self.one($_)) }; @!l[1] = 2; @r.join(',') }
    method grow(@a) { my $n = 0; for @a { @a.push(self.one($_)) if @a < 6; $n++ }; $n }
    method cut(@a) { my $s = ''; for @a { next if self.one($_) == 3; last if $_ == 4; $s ~= $_ }; $s }
    method nested(@a) { my $s = 0; for @a { for @$_ { $s += self.one($_) } }; $s }
    method undef(@a) { my $n = 0; for @a { $n++ if self.def($_) }; $n }
    method def($x) { $x.defined }
}

my $t = Topic.new;
my @a = 1, 2, 3;
$last = $t.sum(@a) for ^400;
is $last, 9, 'a call on each $_';
$last = $t.sum((1, 2, 3)) for ^400;
is $last, 9, 'over a List';
$last = $t.bump(@a) for ^400;
is $last, '401,402,403', 'an `is rw` parameter takes the element';
@a = 1, 2, 3;
$last = $t.both(@a) for ^400;
is @a.join(','), '401,402,403', 'and writes through it in the middle of an iteration';
is $last, 1206 + 1206, 'and $_ reads what was written';
is $t.nine(@a), '9,9,9', 'a raw parameter too';
$last = $t.own for ^400;
is $last, 51 + 3 + 4, '$_ is the element: a store made by a call is seen';
$last = $t.late for ^400;
is $last, '51,71,4', 'also one into a later element';
$last = do { my @g = 1, 2, 3; $t.grow(@g) } for ^400;
is $last, 6, 'an array that grows while it is read';
$last = $t.cut([1, 2, 3, 4, 5]) for ^400;
is $last, '13', 'next and last';
$last = $t.nested([[1, 2], [3]]) for ^400;
is $last, 9, 'a loop inside another';
$last = $t.undef([1, Any, 3, Int]) for ^400;
is $last, 2, 'elements that are type objects';
throws-like { $t.bump((1, 2)) }, X::Parameter::RW, 'a List has no containers to write to';
