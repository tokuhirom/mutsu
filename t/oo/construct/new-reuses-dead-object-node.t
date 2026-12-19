use Test;
use nqp;

# A dying plain object's node may be reused by the next construction of the
# same class (ADR-22816). Reuse must be invisible: every new object starts
# from the class's defaults, has its own identity, and what the dead object
# held is released when it dies.

plan 11;

class P { has $.a is rw; has int $.b is rw; has @.list; }

{
    my $p = P.new;
    $p.a = 42; $p.b = 7; $p.list.push: 1, 2;
    $p = Nil;
    my $q = P.new;
    is $q.a, Any, 'reused object starts with the default scalar';
    is $q.b, 0, 'reused object starts with the native default';
    is $q.list.elems, 0, 'reused object starts with an empty array';
}

{
    my @which;
    for ^5 { my $o = P.new; @which.push: $o.WHICH }
    is @which.unique.elems, 5, 'objects built one after another have distinct identities';
}

{
    my $o = P.new(a => 'x');
    $o = Nil;
    my \n = nqp::create(P);
    nok nqp::attrinited(n, P, '$!a'), 'a reused node is not marked initialized';
}

{
    class Inner { has $.v }
    class Outer { has $.inner }
    my $inner = Inner.new(v => 1);
    my $o = Outer.new(inner => $inner);
    $o = Nil;
    my $o2 = Outer.new;
    is $o2.inner, Any, 'reused outer does not keep the dead object\'s attribute';
    is $inner.v, 1, 'the dead object\'s attribute value is still intact for others';
}

{
    role R { method r { 'r' } }
    my $m = P.new;
    $m does R;
    $m = Nil;
    my $plain = P.new;
    nok $plain.can('r'), 'a node reused after a mixin is a plain object again';
    is $plain.^name, 'P', 'reused node carries the new class name';
}

{
    # A constructor with arguments builds its attributes first and moves
    # them into a reused node.
    class K { has $.x; has $.y = 'dy' }
    my $k = K.new(x => 1, y => 2);
    $k = Nil;
    my $k2 = K.new(x => 3);
    is $k2.x, 3, 'argument stored in a reused node';
    is $k2.y, 'dy', 'default kept when the argument is absent';
}
