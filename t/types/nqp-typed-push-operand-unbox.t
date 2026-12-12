use Test;
use nqp;

# The value operand of `nqp::push_i` / `push_n`, `unshift_i` / `unshift_n`
# and `bindpos_i` / `bindpos_n` is unboxed strictly, as MoarVM does: an `int`
# slot takes an `Int` (a `Bool`, an `is Int` subclass included), a `num` slot
# a `Num`; anything else is refused. NQP converts a native register of the
# other kind, a native `str`, and a string or integer literal at the call site,
# in the bytecode tier and in TRIR alike (#21124). Answers checked against
# rakudo.

plan 24;

class P { has $.x }
class MI is Int { }
class MN is Num { }

sub msg(&code) {
    code();
    CATCH { default { return .message } }
    'no exception'
}

# Refused operands.
{
    my int @i;
    my num @n;
    is msg({ nqp::push_i(@i, P.new(x => 1)) }),
        'This type cannot unbox to a native integer: P6opaque, P', 'push_i of an instance';
    is msg({ nqp::push_n(@n, P.new(x => 1)) }),
        'This type cannot unbox to a native number: P6opaque, P', 'push_n of an instance';
    is msg({ nqp::push_i(@i, P) }), 'Cannot unbox a type object (P) to int.',
        'push_i of a type object';
    is msg({ nqp::push_n(@n, Nil) }), 'Cannot unbox a type object (Nil) to a num.',
        'push_n of Nil';
    my $s = "12";
    is msg({ nqp::push_i(@i, $s) }),
        'This type cannot unbox to a native integer: P6opaque, Str', 'push_i of a boxed Str';
    my $r = 3/2;
    is msg({ nqp::push_n(@n, $r) }),
        'This type cannot unbox to a native number: P6opaque, Rat', 'push_n of a Rat';
    my $o = 4;
    is msg({ nqp::bindpos_n(@n, 0, $o) }),
        'This type cannot unbox to a native number: P6opaque, Int', 'bindpos_n of a boxed Int';
    is msg({ nqp::push_i(@i, 2.5e0) }),
        'This type cannot unbox to a native integer: P6opaque, Num', 'push_i of a num literal';
    is msg({ nqp::push_i(@i, 2 ** 70) }),
        'Cannot unbox 71 bit wide bigint into native integer. Did you mix int and Int or literals?',
        'push_i of a big Int';
}

# Accepted operands.
{
    my int @i;
    nqp::push_i(@i, True);
    nqp::unshift_i(@i, MI.new(5));
    is @i.join(','), '5,1', 'a Bool and an Int subclass instance unbox to an int';
    my num @n;
    nqp::push_n(@n, MN.new(2.5e0));
    is @n.join(','), '2.5', 'a Num subclass instance unboxes to a num';
}

# Call-site conversions.
{
    my num @n;
    nqp::push_n(@n, 7);
    nqp::push_n(@n, "1.5");
    my int $i = 3;
    nqp::push_n(@n, $i);
    nqp::push_n(@n, nqp::add_i(1, 2));
    my str $s = "2.5";
    nqp::unshift_n(@n, $s);
    nqp::bindpos_n(@n, 5, 9);
    is @n.join(','), '2.5,7,1.5,3,3,9', 'int and str literals, registers and op results to num';

    my int @j;
    nqp::push_i(@j, "12");
    my num $f = 4.5e0;
    nqp::push_i(@j, $f);
    nqp::push_i(@j, nqp::div_n(7e0, 2e0));
    my str $t = "8";
    nqp::bindpos_i(@j, 3, $t);
    is @j.join(','), '12,4,3,8', 'str literals, num registers, num op results and str registers to int';
}

# The same shapes inside routines, which TRIR compiles.
sub to-num(int $i, num $f, str $s) {
    my num @n;
    nqp::push_n(@n, $i);
    nqp::push_n(@n, $f);
    nqp::push_n(@n, $s);
    nqp::push_n(@n, 6);
    @n.join(',')
}
is to-num(1, 2.5e0, "3.5"), '1,2.5,3.5,6', 'native params to num in a routine';

sub to-int(int $i, num $f, str $s) {
    my int @j;
    nqp::push_i(@j, $i);
    nqp::push_i(@j, $f);
    nqp::push_i(@j, $s);
    nqp::push_i(@j, "4");
    @j.join(',')
}
is to-int(1, 2.7e0, "3"), '1,2,3,4', 'native params to int in a routine';

sub to-str(num $f) {
    my str @s;
    nqp::push_s(@s, $f);
    @s.join(',')
}
is to-str(0.25e0), '0.25', 'a native num param to str in a routine';

sub refuse-boxed() {
    my num @n;
    my $o = 4;
    msg({ nqp::push_n(@n, $o) })
}
is refuse-boxed(), 'This type cannot unbox to a native number: P6opaque, Int',
    'a boxed Int is still refused in a routine';

sub hot-loop() {
    my int @j;
    my num $f = 1.9e0;
    for ^2000 { nqp::push_i(@j, $f) }
    @j.elems ~ ' ' ~ @j[1999]
}
is hot-loop(), '2000 1', 'a num register to int in a hot loop';

# unshift and bindpos refuse the same operands.
{
    my int @i;
    my num @n;
    is msg({ nqp::unshift_i(@i, "x") }), 'no exception', 'unshift_i of a str literal converts it';
    is @i.join(','), '0', 'a str literal that is no number converts to 0';
    my $s = "x";
    is msg({ nqp::unshift_i(@i, $s) }),
        'This type cannot unbox to a native integer: P6opaque, Str', 'unshift_i of a boxed Str';
    is msg({ nqp::unshift_n(@n, P) }), 'Cannot unbox a type object (P) to a num.',
        'unshift_n of a type object';
    is msg({ nqp::bindpos_i(@i, 0, P.new) }),
        'This type cannot unbox to a native integer: P6opaque, P', 'bindpos_i of an instance';
    is msg({ nqp::bindpos_n(@n, 0, "1e1") }), 'no exception', 'bindpos_n of a str literal converts it';
}
