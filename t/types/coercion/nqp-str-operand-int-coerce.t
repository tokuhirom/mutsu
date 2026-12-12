use v6;
use Test;
use nqp;

# NQP coerces a native int or num register to a native str when it is the
# `str` operand of `nqp::push_s` / `nqp::bindpos_s` (#21017). The bytecode
# compiler emits that coercion for a variable declared with a native int or
# num type, as TRIR does with `IntToStr`; a boxed `Int` in a plain `Scalar`
# is still refused, as on rakudo. Expected values checked against rakudo.

plan 7;

{
    my str @a;
    my int $n = 7;
    nqp::push_s(@a, $n);
    is @a.join(','), '7', 'push_s of a native int variable';
}

{
    my str @a;
    my num $f = 1.5e0;
    nqp::push_s(@a, $f);
    is @a.join(','), '1.5', 'push_s of a native num variable';
}

{
    my str @a = 'x', 'y';
    my int $n = -3;
    nqp::bindpos_s(@a, 1, $n);
    is @a.join(','), 'x,-3', 'bindpos_s of a native int variable';
}

{
    my str @a;
    sub f(int $i) { nqp::push_s(@a, $i) }
    f(9);
    is @a.join(','), '9', 'push_s of a native int parameter';
}

{
    my str @a;
    my int8 $b = -5;
    nqp::push_s(@a, $b);
    is @a.join(','), '-5', 'push_s of a sized native int variable';
}

{
    my str @a;
    my $o = 5;
    throws-like { nqp::push_s(@a, $o) }, Exception,
        message => 'This type cannot unbox to a native string: P6opaque, Int',
        'a boxed Int in a Scalar is still refused';
}

# A hot loop, so the TRIR tier and the bytecode tier both run the shape.
{
    sub fill() {
        my str @b;
        my int $i = 3;
        for ^2000 { nqp::push_s(@b, $i); nqp::bindpos_s(@b, 0, $i) }
        @b.elems ~ ' ' ~ @b[0] ~ ' ' ~ @b[1999]
    }
    is fill(), '2000 3 3', 'native int operand in a hot loop';
}
