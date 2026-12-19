use Test;

plan 8;

# `self` is the decontainerized invocant: its `.VAR` is the object itself,
# not a Scalar, however the receiver arrived (#22843).
class L {
    method v() { self.VAR.^name }
    method same() { self.VAR === self }
    method in-closure() { my &c = { self.VAR.^name }; c() }
    method in-map() { (1, 2).map({ self.VAR.^name }).join(',') }
    method copied() { my $s = self; $s.VAR.^name }
}
my @o = L.new;
is @o.tail.v, 'L', 'receiver from .tail';
is @o[0].v, 'L', 'receiver from an element';
my $x = L.new;
is $x.v, 'L', 'receiver from a variable';
is L.v, 'L', 'type object receiver';
ok $x.same, 'self.VAR is self';
is $x.in-closure, 'L', 'inside a closure';
is $x.in-map, 'L,L', 'inside a .map block';
is $x.copied, 'Scalar', 'a variable holding self still has its Scalar';
