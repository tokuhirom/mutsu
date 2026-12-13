# nqp integer ops read a uint64 operand as its 64-bit word

An `nqp::*_i` op (`bitshiftr_i`, `sub_i`, `bitand_i`, ...) converted its
operand with the ordinary Int conversion, which saturates anything above
`int64` range. A `uint64` holding `0xFFFF_FFFF_FFFF_FFFF` therefore reached
the op as `0x7FFF_FFFF_FFFF_FFFF`, and `nqp::bitshiftr_i($u, 1)` gave
`4611686018427387903` where Rakudo gives `-1` (#21685).

An operand in `uint64` range now reads as the unsigned word MoarVM's
register holds, so its bit pattern is what the op sees. Bits' `bitcnt` over
a `uint64` (a SWAR popcount) counts correctly again, and its `t/01-basic.t`
passes 78/78.
