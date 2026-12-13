use Test;
use NativeCall;

# MoarVM allocates a CArray's storage in power-of-two element counts (at least
# 4) and zero-fills the slack past `elems`. Bindings lean on that: Net::ZMQ hands
# a one-element `CArray[int32]` to `zmq_getsockopt`'s `size_t *optvallen`, so the
# C side reads 8 bytes where the array holds 4. The slack must read as zero.

sub read8(CArray[int64] $dst, CArray[int32] $src, size_t $n) returns Pointer
    is native('c', v6) is symbol('memcpy') { * }

my $len = CArray[int32].new;
$len[0] = 4;
my $out = CArray[int64].new(-1);
read8($out, $len, 8);
is $out[0], 4, 'a grown one-element CArray[int32] reads as a zero-extended size_t';

my $ctor = CArray[int32].new(7);
$out[0] = -1;
read8($out, $ctor, 8);
is $ctor.elems, 1, 'the slack is not an element';
is $out[0], 7, 'a constructed one-element CArray[int32] is zero-extended too';

my $three = CArray[int32].new(1, 2, 3);
my $wide = CArray[int64].new(-1, -1);
read8($wide, $three, 16);
is $wide[1], 3, 'the slack after the last of three elements reads as zero';
is $three.elems, 3, 'and the array still has three elements';

# Element-wise reads and writes are unaffected.
$len[1] = 9;
is-deeply $len.list, (4, 9), 'growing the array afterwards keeps its elements';

done-testing;
