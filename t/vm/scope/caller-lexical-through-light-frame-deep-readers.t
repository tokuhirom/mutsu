use Test;
use nqp;

# `nqp::getlexcaller` walks every caller frame and `CALLER::CALLER::` reads
# past the immediate caller, so a light call's caller-frame entry is reachable
# by name here: it must carry the calling frame's slot-only locals (#7565,
# `DEEP_CALLER_READ_SEEN`).

plan 3;

sub reader() { nqp::getlexcaller('$v') }
sub mid() { reader() }
my $v = 42;
$v++;
is mid(), 43, 'nqp::getlexcaller through a light frame sees a slot-only local';
$v = 'x';
is mid(), 'x', 'and its latest store';

sub peek() { $CALLER::CALLER::w }
sub mid3() { peek() }
my $w is dynamic = 5;
$w++;
is mid3(), 6, 'CALLER::CALLER:: through a light frame';
