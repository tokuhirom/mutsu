use Test;

# A method's `--> Node:D` names the `Node` its declaration sees. A caller's
# block that declares its own `my class Node` must not change what the
# return check accepts, even after a module routine ran (#22631).

plan 4;

class Node22631 {
    has $.v;
    method grow($n --> Node22631:D) { Node22631.new(v => $!v + $n) }
}

ok 1, 'a module routine ran first';
{
    my class Node22631 { has $.v = 'inner' }
    my $o = OUTER::Node22631.new(v => 5);
    is $o.grow(1).v, 6, 'the outer class satisfies its own return type';
    is $o.grow(2).v, 7, 'and again on a later call';
    nok $o ~~ Node22631, 'the block still sees its own class';
}
