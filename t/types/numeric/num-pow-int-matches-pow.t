use Test;

# `Num ** Int` (and an integral `Num` exponent of an `Int`) is computed the way
# rakudo's `nqp::pow_n` computes it: correctly rounded, and a subnormal result
# stays one instead of underflowing through `1 / Inf`.

plan 8;

is 2e0 ** -1074, 5e-324, 'the smallest subnormal';
ok 2e0 ** -1030 > 0, 'a subnormal power is not zero';
is 2 ** -1074e0, 5e-324, 'an Int base with an integral Num exponent';
is 0.1e0 ** 3, 0.0010000000000000002, '0.1e0 ** 3';
is (1.1e0 ** 10).Str, '2.5937424601000023', '1.1e0 ** 10 is correctly rounded';
is (3.7e0 ** -7).Str, '0.00010533869446181866', 'a negative exponent';
is (1.0000001e0 ** 1000000).Str, '1.1051709126143208', 'a large exponent';
is (-8e0) ** -3, -0.001953125e0, 'a negative base keeps its sign';
