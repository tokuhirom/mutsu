# `$h{$k}` as a method argument in a specialized body, in a program where some
# method does bind an argument to its caller's container.
use Test;

plan 9;

class Raw {
    method set(\x) { x = 9; 1 }
    method feed($a, \x) { x = 5; $a }
}
class Plain {
    method set($x) { $x + 1 }
    method sum(@p) { @p[0] + @p[1] }
    method second($a, $x) { $a + $x }
}
class Use {
    has %!rows = a => [1, 2], b => [3, 4];
    has %!nums = a => 1, b => 2;
    method row($r, $k)    { $r.sum(%!rows{$k}) }
    method hand($r, $k)   { $r.set(%!nums{$k}) }
    method second($r, $k) { $r.second(10, %!nums{$k}) }
    method feed($r, $k)   { $r.feed(10, %!nums{$k}) }
    method pair($k)       { Pair.new($k, %!nums{$k}) }
    method num($k)        { %!nums{$k} }
    method store($k, $v)  { %!nums{$k} = $v }
}

my $u = Use.new;
my ($plain, $raw) = Plain.new, Raw.new;
my $sum = 0;
for ^2000 {
    $sum += $u.row($plain, 'b') + $u.hand($plain, 'a') + $u.second($plain, 'b');
}
is $sum, 2000 * (7 + 2 + 12), 'plain callees read the elements';
is $u.num('a'), 1, 'and leave them alone';

is $u.hand($raw, 'a'), 1, 'the same call of a method that binds its argument raw';
is $u.num('a'), 9, 'writes the element';
is $u.hand($plain, 'a'), 10, 'a plain callee reads the new value';

$u.feed($raw, 'b') for ^500;
is $u.num('b'), 5, 'a raw second parameter writes the element too';
is $u.second($plain, 'b'), 15, 'and a plain one reads it';

my $pair;
$pair = $u.pair('a') for ^500;
$u.store('a', 77);
is $pair.value, 77, 'Pair.new keeps the container of the element';
$pair.value = 6;
is $u.num('a'), 6, 'in both directions';
