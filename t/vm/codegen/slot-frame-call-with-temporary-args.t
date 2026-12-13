use Test;

# ADR-18393 stage 2 (READONLY_OBS): a slot-frame body may call a method with
# arguments when every argument is a temporary it computed. A parameter or
# attribute passed on as is keeps the lean frame, whose readonly scope
# refuses an `is rw` binding of it (and an attribute's container is
# writable through it).

plan 14;

class C {
    has $.x = 5;
    method double($v) { $v * 2 }
    method set-rw($v is rw) { $v = 99 }
    method raw($v is raw) { $v }
    method plus-one($a) { self.double($a + 1) }
    method two-args($a) { self.sum2($a * 2, 3) }
    method sum2($p, $q) { $p + $q }
    method sub-of($s) { $s.substr(1, 2) }
    method attr-arg($a) { self.double($!x + $a) }
    method pass-param($a) { self.double($a) }
    method rw-temp($a) { self.set-rw($a + 1) }
    method rw-param($a) { self.set-rw($a) }
    method rw-attr() { self.set-rw($!x) }
    method raw-temp($a) { self.raw($a * 3) }
    method pair-arg($a) { self.double((a => $a).value + 0) }
}

my $o = C.new;
is $o.plus-one(4), 10, 'self call with a computed argument';
is $o.two-args(5), 13, 'two computed arguments';
is $o.sub-of("hello"), "el", 'constant arguments on a parameter receiver';
is $o.attr-arg(1), 12, 'an argument computed from an attribute';
is $o.pass-param(21), 42, 'a parameter passed on as is';
is $o.raw-temp(2), 6, 'a temporary to an is raw parameter';

throws-like { $o.rw-temp(1) }, X::Parameter::RW, 'a temporary to an is rw parameter';
throws-like { $o.rw-param(1) }, X::Parameter::RW, 'a readonly parameter to an is rw parameter';
my $v = 7;
throws-like { $o.rw-param($v) }, X::Parameter::RW, 'the same with a variable argument';
is $v, 7, 'the caller variable is untouched';
{
    my $w = C.new;
    lives-ok { $w.rw-attr }, 'an attribute (a writable container) to an is rw parameter';
    is $w.x, 99, 'the callee wrote the attribute';
}

my $s = 0;
$s += $o.plus-one($_) for ^100;
is $s, 10100, 'repeated calls';

my @r = await (^4).map: -> $t { start { my $acc = 0; $acc += $o.two-args($_) for ^200; $acc } };
is-deeply @r, [40400 xx 4], 'concurrent calls';
