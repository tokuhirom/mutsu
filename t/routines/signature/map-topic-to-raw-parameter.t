use Test;

# `$_` of a `.map` block handed to a parameter that binds its argument's
# container: the parameter is the array's element.

plan 33;

sub id(\x) { x }
sub store(\x) { x = 9; x }
sub kind(\x) { x.VAR.^name }
sub same(\x) { my $y := x; $y = 7; x }

class O {
    method id(\x) { x }
    method store(\x) { x = 9; x }
    method raw($x is raw) { $x = 5; $x }
    method kind(\x) { x.VAR.^name }
    method bind(\x) { my $y := x; $y = 7; x }
    method relay(\x) { self.store(x) }
    method later(\x) { my &k = { x }; &k }
}
my $o = O.new;

{
    my @a = 1, 2, 3;
    is-deeply @a.map({ id($_) }).List, (1, 2, 3), 'a sub answers the element';
    is-deeply @a.map({ kind($_) }).List, ('Scalar' xx 3).List, 'it has a container';
    is-deeply @a.map({ store($_) }).List, (9, 9, 9), 'a sub stores';
    is-deeply @a, [9, 9, 9], 'into the elements';
    is-deeply @a.map({ same($_) }).List, (7, 7, 7), 'through an alias';
    is-deeply @a, [7, 7, 7], 'into the elements';
}
{
    my @a = 1, 2, 3;
    is-deeply @a.map({ $o.id($_) }).List, (1, 2, 3), 'a method answers the element';
    is-deeply @a.map({ $o.kind($_) }).List, ('Scalar' xx 3).List, 'it has a container';
    is-deeply @a.map({ $o.store($_) }).List, (9, 9, 9), 'a method stores';
    is-deeply @a, [9, 9, 9], 'into the elements';
    is-deeply @a.map({ $o.raw($_) }).List, (5, 5, 5), 'an is raw parameter';
    is-deeply @a, [5, 5, 5], 'stores too';
    is-deeply @a.map({ $o.bind($_) }).List, (7, 7, 7), 'through an alias';
    is-deeply @a, [7, 7, 7], 'into the elements';
    is-deeply @a.map({ $o.relay($_) }).List, (9, 9, 9), 'through another method';
    is-deeply @a, [9, 9, 9], 'into the elements';
}
{
    my @a = 1, 2, 3;
    my @k = @a.map({ $o.later($_) });
    @a[1] = 20;
    is-deeply @k.map({ $_() }).List, (1, 20, 3), 'a closure over the parameter sees the element';
}
{
    my @a = 1, 2;
    is-deeply @a.map({ $_ = 4; $o.id($_) }).List, (4, 4), 'an assigned topic';
    is-deeply @a, [4, 4], 'was written';
}
{
    my Int @t = 1, 2;
    for 1..2 {
        throws-like { @t.map({ store-str($_) }).eager }, X::TypeCheck::Assignment,
            'a typed element refuses';
        is-deeply @t, Array[Int].new(1, 2), 'and keeps its value';
    }
    sub store-str(\x) { x = 'no' }
    dies-ok { (1, 2).map({ $o.store($_) }).eager }, 'a list has no containers';
}
{
    my @a = 1, 2;
    my $first := @a[0];
    my $second := @a[1];
    is-deeply @a.map({ same($_) }).List, (7, 7), 'elements that are containers already';
    is-deeply ($first, $second), (7, 7), 'are the ones written';
}
# A topic whose container is not the element's own: the parameter still has one
# to bind on, and what is stored through it reaches the topic.
for 1..2 {
    my @a = 1, 2;
    @a.map({ $_ = 3; same($_) }).eager;
    is-deeply @a, [7, 7], "an assigned topic, call $_";
}
{
    my @a = 1, 2;
    @a.map({ given $_ { same($_) } }).eager;
    is-deeply @a, [7, 7], 'the topic of an inner given';
}
# A callee that keeps the container of an assigned topic.
my $kept;
sub keep(\x) { $kept := x }
for 1..2 {
    my @a = 1, 2;
    @a.map({ $_ = 31; keep($_); 1 }).eager;
    $kept = 77;
    is-deeply @a, [31, 77], "the kept container is the element, call $_";
}
{
    sub writes(\x) { x = 9 }
    sub relays(\x) { writes(x); x }
    my @a = 1, 5, 6;
    my $r := @a[0];
    is-deeply @a.map({ relays($_); $_ = 32; $_ }).List, (32, 32, 32), 'one element is a container';
    is-deeply @a.map({ $_ = 31; relays($_); $_ }).List, (9, 9, 9), 'and the topic is assigned first';
}
