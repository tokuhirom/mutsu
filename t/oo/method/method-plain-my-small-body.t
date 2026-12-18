use Test;

# A small method body that declares plain `my` scalars runs in a lighter
# frame; the declarations behave as in any other method.

plan 13;

class P {
    method dm($a) { my $t = $a + 1; $t * 2 }
    method two($a) { my $x = $a * 2; my $y = $x + 1; $x + $y }
    method cond($a) { my $r = $a > 2 ?? $a.Int !! 0; $r + 1 }
    method nil($a) { my $n; $n }
    method seq($a) { my $s = (1..$a).Seq; $s.elems }
    method lst($a) { my $l = (1, 2, $a).List; $l.elems }
    method str($a) { my $z = $a ~ 'x'; $z ~ $z }
    method shadow($t) { my $u = $t + 100; $u }
}
my $o = P.new;

my $s = 0;
$s += $o.dm($_) for ^5;
is $s, 30, 'my local over repeated calls';
is (^4).map({ $o.two($_) }).join(','), '1,5,9,13', 'two locals';
is (^5).map({ $o.cond($_) }).join(','), '1,1,1,4,5', 'local from a ternary';
is $o.nil(1).^name, 'Any', 'a declared local without initializer is Any';
is $o.seq(4), 4, 'a Seq in a local';
is $o.lst(9), 3, 'a List in a local';
is $o.str('ab'), 'abxabx', 'a Str in a local';

my $t = 'outer';
is $o.dm(1), 4, 'call with a same-named caller variable';
is $t, 'outer', 'the caller variable is untouched';
{
    my $u = 'caller u';
    is $o.shadow(1), 101, 'a local named like a caller local';
    is $u, 'caller u', 'and the caller local keeps its value';
}

sub f($t) {
    my $r = $o.dm($t);
    try { $t = 5 };
    ($r, $!.message)
}
is-deeply f(2), (6, 'Cannot assign to a readonly variable or a value'),
    'a caller readonly parameter of the same name stays readonly';

my $x = 0;
for ^3 { my $t = $_; $x += $o.dm($t) + $t }
is $x, 15, 'loop locals of the same name around the call';
