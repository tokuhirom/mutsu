use v6;
use nqp;
use Test;

# An nqp::*_i op reads its operand as the 64-bit register MoarVM holds:
# a uint64 above int64 range is that unsigned word, so its bit pattern
# (-1 for 2**64 - 1) is what the op sees. Bits' bitcnt(uint64) is a SWAR
# popcount built on bitshiftr_i / sub_i over such a value.

plan 4;

my uint64 $u = 0xFFFF_FFFF_FFFF_FFFF;
is nqp::bitshiftr_i($u, 1), -1, 'bitshiftr_i sees the word of a full uint64';
is nqp::sub_i($u, 1), -2, 'sub_i sees the word of a full uint64';
is nqp::bitand_i($u, 0xFF), 255, 'bitand_i on a full uint64 keeps low bits';
is nqp::add_i(5, 7), 12, 'small operands are unchanged';
