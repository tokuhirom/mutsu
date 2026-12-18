use Test;

# Small method bodies that pass their parameters on to other methods, call
# private methods on self, or return a parameter run in a lighter frame;
# parameters stay readonly for the callees.

plan 14;

class P {
    has $.n = 0;
    method id($x) { $x }
    method pa($a) { self.id($a) }
    method two($a, $b) { self.id($a) + self.id($b) }
    method !priv($a, $b) { $a * 10 + $b }
    method pr($a) { self!priv($a, 2) }
    method rw-callee($x is rw) { $x = 99 }
    method pass-rw($a) { self.rw-callee($a) }
    method raw-callee(\x) { x }
    method pass-raw($a) { self.raw-callee($a) }
    method on-param($a, $b) { $a.add($b) }
}
class Q { method add($v) { $v + 1 } }
my $o = P.new;

my $s = 0;
$s += $o.pa($_) for ^5;
is $s, 10, 'a parameter passed on, repeated';
is (^3).map({ $o.two($_, 10) }).join(','), '10,11,12', 'two parameters passed on';
is (^3).map({ $o.pr($_) }).join(','), '2,12,22', 'a private call with a parameter';
throws-like { for ^3 { $o.pass-rw($_) } }, X::Parameter::RW, 'a parameter passed to an is rw callee is refused';
my $v = 5;
throws-like { $o.pass-rw($v) }, X::Parameter::RW, 'also for a caller variable';
is $v, 5, 'and the caller variable is unchanged';
is (^3).map({ $o.pass-raw($_) }).join(','), '0,1,2', 'an is raw callee sees the value';
is $o.on-param(Q.new, 4), 5, 'a call on a parameter with a parameter argument';
is $o.id('x'), 'x', 'returning a parameter';
my @r = (^4).map({ $o.id($_) });
is @r.join(','), '0,1,2,3', 'returning a parameter, repeated';

sub f($a) {
    my $r = $o.pa($a);
    try { $a = 3 };
    ($r, $!.message)
}
is-deeply f(7), (7, 'Cannot assign to a readonly variable or a value'),
    'a caller readonly parameter of the same name stays readonly';
my $w = 1;
$o.pa($w);
$w = 2;
is $w, 2, 'a caller variable passed through stays writable';

# A container-protocol call on a parameter or the invocant reaches an
# `is Hash` instance's own storage.
class HS is Hash { method bind-self($k, $v) { self.BIND-KEY($k, $v) } }
class HB { method bind-on($h, $k) { $h.BIND-KEY($k, 7) } }
my $hs = HS.new;
$hs.bind-self("k$_", $_) for ^3;
is $hs.keys.sort.join(','), 'k0,k1,k2', 'self.BIND-KEY with parameters, repeated';
HB.new.bind-on($hs, "p$_") for ^3;
is $hs<p2>, 7, '$param.BIND-KEY with a parameter, repeated';
