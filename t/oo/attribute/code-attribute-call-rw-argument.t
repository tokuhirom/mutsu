# `&!code(ARG)` hands its argument's container over when the code held in the
# attribute binds it `is rw`, `is raw` or as the topic, as `$code(ARG)` does.
use Test;

class C {
    has &.g;
    has &!raw = -> \x { x = 5 };
    has &!topic = { $_ = 8 };
    has &!copy = -> $x is copy { $x = 6; $x };
    has &!second = -> $x, $y is rw { $y = $x };
    has $.v is rw = 1;
    method elem(@a) { &!g(@a[0]); @a }
    method key(%h) { &!g(%h<k>); %h }
    method raw(@a) { &!raw(@a[1]); @a }
    method topic(@a) { &!topic(@a[2]); @a }
    method copy(@a) { &!copy(@a[0]) }
    method second(@a) { &!second(@a[0], @a[1]); @a }
    method accessor { &!g(self.v); $!v }
    method variable { my $n = 1; &!g($n); $n }
    method swap(&n) { &!g = &n }
}

my $c = C.new(g => -> $x is rw { $x = 9 });
for ^3 {
    is-deeply $c.elem([1, 2, 3]), [9, 2, 3], 'an array element';
    is-deeply $c.key({ k => 1 }), { k => 9 }, 'a hash element';
    is-deeply $c.raw([1, 2, 3]), [1, 5, 3], 'a sigilless parameter';
    is-deeply $c.topic([1, 2, 3]), [1, 2, 8], 'the topic of a bare block';
    my @a = 1, 2, 3;
    is $c.copy(@a), 6, 'a copy parameter';
    is-deeply @a, [1, 2, 3], '... leaves the element alone';
    is-deeply $c.second([1, 2, 3]), [1, 1, 3], 'the second argument';
    $c.v = 1;
    is $c.accessor, 9, 'an accessor';
    is $c.variable, 9, 'a variable';
}

# The attribute is read at each call.
$c.swap(-> $x { $x + 1 });
is-deeply $c.elem([1, 2, 3]), [1, 2, 3], 'the code stored later is asked';
$c.swap(-> $x is rw { $x = 4 });
is-deeply $c.elem([1, 2, 3]), [4, 2, 3], '... and so is the next one';

# The caller's class has a same-named attribute with another signature.
class Outer {
    has &!g = -> $x is rw { $x = 'outer' };
    method run($inner, @a) { $inner.elem(@a) }
}
my $plain = C.new(g => -> $x { $x });
is-deeply Outer.new.run($plain, [1, 2]), [1, 2], q{a caller's attribute does not answer};

done-testing;
