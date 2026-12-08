use Test;

# `lcm` answers the same at every operand width: machine-width operands take
# a binary-gcd fast path, and a result past 64 bits (or a BigInt operand)
# still comes back exact.

plan 10;

is 4 lcm 6, 12, 'small operands';
is -4 lcm 6, 12, 'the result is non-negative';
is 0 lcm 5, 0, 'a zero operand gives 0';
is 7 lcm 0, 0, '... on either side';
is (2**62) lcm 3, 13835058055282163712, 'a result past i64';
is (2**63 - 1) lcm (2**62), 42535295865117307928310139910543638528,
    'a result past u64';
is (2**100) lcm 6, 3802951800684688204490109616128, 'a BigInt operand';
is ([lcm] 1..40), 5342931457063200, 'a reduction';
is '12' lcm 8, 24, 'a numeric Str operand';
isa-ok (4 lcm 6), Int, 'an Int result';
