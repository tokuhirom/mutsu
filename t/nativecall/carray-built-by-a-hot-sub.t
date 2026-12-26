# Subs that build a typed CArray from a list on every call (ADR-22989): the
# construction, the element stores, the loop over `.list.kv` and the return
# type run in a compiled body. Each shape is called often enough to get one.

use Test;
use NativeCall;

plan 22;

sub words(Positional:D $word --> CArray[Str]) {
    my $result = CArray[Str].new;
    for $word.list.kv -> $i, $token { $result[$i] = $token.Str }
    $result[$word.elems] = Str;
    $result
}
my @a = <a b c>;
my $r;
for ^400 { $r = words(@a) }
isa-ok $r, CArray[Str], 'the result is a CArray[Str]';
is-deeply $r[^4], ('a', 'b', 'c', Str), 'an Array';
for ^10 { $r = words((1, 'x', 2.5)) }
is-deeply $r[^4], ('1', 'x', '2.5', Str), 'a List of mixed values';
is-deeply words(())[^1], (Str,), 'an empty List';
is-deeply words($['p', 'q'])[^3], ('p', 'q', Str), 'an itemized Array';
is-deeply words((1, 2).Seq.cache)[^3], ('1', '2', Str), 'a cached Seq';
is-deeply words(1..3)[^4], ('1', '2', '3', Str), 'a Range';
my $one = words(@a);
my $two = words(@a);
$one[0] = 'changed';
is $two[0], 'a', 'every call makes its own CArray';
throws-like { words(42) }, X::TypeCheck::Binding, 'not Positional';
throws-like { words(Array) }, Exception, 'a type object where :D is asked';

sub ints(@l) {
    my $c = CArray[int32].new;
    for @l.kv -> $i, $v { $c[$i] = $v }
    $c
}
for ^400 { $r = ints([3, 1, 2]) }
is-deeply $r[^3].map(*.Int).List, (3, 1, 2), 'CArray[int32]';
is-deeply ints([7])[0].Int, 7, 'one element';

sub nums($l) {
    my $c = CArray[num64].new;
    for $l.list.kv -> $i, $v { $c[$i] = $v }
    $c
}
for ^400 { $r = nums((1e0, 2.5e0)) }
is-deeply $r[^2].List, (1e0, 2.5e0), 'CArray[num64]';
throws-like { nums((1e0, 'x')) }, Exception, 'a value of another type is refused';

# The array is the caller's: what a refused store follows stays stored once.
my $stores = 0;
class Counted { method Str { $stores++; 'counted' } }
sub fill($c, $l) {
    my $t = $c;
    for $l.list.kv -> $i, $v { $t[$i] = $v.Str }
    $t.elems
}
my $shared = CArray[Str].new;
for ^400 { fill($shared, ('a', 'b')) }
is-deeply $shared[^2], ('a', 'b'), 'the caller sees the stores';
is fill($shared, (Counted.new, 'z')), 2, 'an object with a .Str of its own';
is $stores, 1, 'whose .Str ran once';
is $shared[0], 'counted', 'and is stored';

# A plain Array in the same place.
sub into($t, $l) {
    my $x = $t;
    for $l.list.kv -> $i, $v { $x[$i] = $v }
    $x
}
for ^400 { into([], (1, 2)) }
is-deeply into([], (1, 2)), [1, 2], 'an Array instead of a CArray';

sub wrong(--> CArray[Str]) { my $c = CArray[int32].new; $c }
my $refused = 0;
for ^400 { try { wrong(); CATCH { default { $refused++ } } } }
is $refused, 400, 'a CArray of another type fails the return type';

my class List { has $.n }
sub shadowed(List:D $x) { my $y = $x; $y.^name }
for ^400 { shadowed(List.new(n => 1)) }
is shadowed(List.new(n => 1)), 'List', 'a parameter of a type named like a core one';
nok (try shadowed(<a b>)), 'which a core List does not satisfy';
