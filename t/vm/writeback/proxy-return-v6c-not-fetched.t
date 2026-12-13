use v6.c;
use Test;

plan 6;

# Under 6.c a routine that is not `is rw` returns a Proxy without FETCHing
# it (rakudo's `nqp::p6decontrv_6c`), so the caller can bind and assign
# through it (Proxy::Watched, #21684). A Scalar is still decontainerized.

my $s = 0;
sub make-proxy() is rw {
    Proxy.new(FETCH => method { $s }, STORE => method ($n) { $s = $n })
}
sub plain() { Proxy.new(FETCH => method { $s }, STORE => method ($n) { $s = $n }) }

my $c := plain();
$c = 9;
is $s, 9, 'a plain 6.c sub hands its Proxy back unFETCHed';

sub forward() { make-proxy() }
my $f := forward();
$f = 10;
is $s, 10, 'a 6.c sub forwarding an rw call keeps the Proxy';

proto sub through-proto(|) is rw {*}
multi sub through-proto() { make-proxy() }
my $p := through-proto();
$p = 11;
is $s, 11, 'a 6.c multi candidate behind an rw proto keeps the Proxy';

multi sub bare-multi() { make-proxy() }
my $m := bare-multi();
$m = 12;
is $s, 12, 'a 6.c multi keeps the Proxy';

sub scalar() { my $v = 5; $v }
my $sc := scalar();
is $sc.VAR.^name, 'Int', 'a returned Scalar is still decontainerized';

is plain(), 12, 'reading the returned Proxy FETCHes it';
