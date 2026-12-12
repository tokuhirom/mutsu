use v6;
use Test;
use nqp;

# MoarVM's unboxing refusal names the operand's type by its debug name:
# a class instance and an enum value name their own type, a value with a
# role mixed in is `X+{R} mixin`, and a type object (`Nil` included) gets
# the "Cannot unbox a type object" message (#21018). Messages checked
# against rakudo.

plan 11;

class P { has $.x }
role R { }
enum E <a b>;

sub msg(&code) {
    code();
    CATCH { default { return .message } }
    'no exception'
}

my str @s;
is msg({ nqp::push_s(@s, P.new(x => 1)) }),
    'This type cannot unbox to a native string: P6opaque, P',
    'push_s of a class instance names the class';
is msg({ nqp::bindpos_s(@s, 0, P.new) }),
    'This type cannot unbox to a native string: P6opaque, P',
    'bindpos_s of a class instance names the class';
is msg({ nqp::push_s(@s, E::a) }),
    'This type cannot unbox to a native string: P6opaque, E',
    'push_s of an enum value names the enum';
is msg({ nqp::push_s(@s, 5 but R) }),
    'This type cannot unbox to a native string: P6opaque, Int+{R} mixin',
    'push_s of a value with a role mixed in';
is msg({ nqp::push_s(@s, P.new but R) }),
    'This type cannot unbox to a native string: P6opaque, P+{R} mixin',
    'push_s of an instance with a role mixed in';
is msg({ nqp::push_s(@s, P) }),
    'Cannot unbox a type object (P) to a str.',
    'push_s of a type object';
is msg({ nqp::push_s(@s, Nil) }),
    'Cannot unbox a type object (Nil) to a str.',
    'push_s of Nil';
is msg({ nqp::unbox_s(Nil) }),
    'Cannot unbox a type object (Nil) to a str.',
    'unbox_s of Nil';
is msg({ nqp::unbox_n(P.new) }),
    'This type cannot unbox to a native number: P6opaque, P',
    'unbox_n of a class instance names the class';
is msg({ nqp::unbox_n(E::a) }),
    'This type cannot unbox to a native number: P6opaque, E',
    'unbox_n of an enum value names the enum';
is msg({ nqp::unbox_n(5 but R) }),
    'This type cannot unbox to a native number: P6opaque, Int+{R} mixin',
    'unbox_n of a value with a role mixed in';
