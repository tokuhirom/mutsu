use Test;

# A routine's plain parameter returned bare is its read-only Scalar (#17094).
# That Scalar is no writable container: an `is rw` parameter refuses it, and
# multi dispatch skips an `is rw` candidate for it (#20137, #20143: PDF::COS's
# `coerce-to`). Every answer is rakudo's; checked against it.

plan 9;

sub s($k) { $k }
sub rw($a is rw) { $a.VAR.^name }

throws-like { rw(s(1)) }, X::Parameter::RW, 'a returned parameter is not rw-bindable';
my $v := s(1);
throws-like { rw($v) }, X::Parameter::RW, 'nor a variable bound to it';

multi m($x is rw) { 'rw' }
multi m($x) { 'ro' }
is m(s(2)), 'ro', 'multi dispatch skips the rw candidate';
sub fwd($p) { m($p) }
is fwd(3), 'ro', 'a forwarded parameter picks the read-only candidate';
my $w = 4;
is m($w), 'rw', 'a variable still picks the rw candidate';
is m(s($w)), 'ro', 'a variable passed through a routine does not';

class C {
    method coerce-to($a is raw) { self.ct($a) }
    multi method ct($o is rw) { $o = 1; 'rw' }
    multi method ct($o) { 'ro' }
}
sub tie($l is rw) { C.coerce-to($l) }
my %h = a => 5;
is tie(%h<a>), 'rw', 'a hash element relayed through is rw and is raw stays writable';
is %h<a>, 1, '... and is written';
sub g($p) { C.coerce-to($p) }
is g(6), 'ro', 'a parameter relayed through is raw stays read-only';
