use Test;

plan 15;

# `$_ = 3` in the block of a `.map` leaves a plain value in the topic. A raw
# parameter given it, and what the callee binds to that, is the element. The
# slurpy with a `where` keeps the calls off the light paths.

sub bound(\x, *@r where { True }) { my $y := x; $y = 7; x }
class A {
    method bound(\x, *@r where { True }) { my $y := x; $y = 7; x }
    method rw($x is rw) { $x = 7 }
    method push(\x) { my $y := x; $y.push: 7; x }
}
my &code = -> \x, *@r { my $y := x; $y = 7; x };

{
    my @a = 1, 2;
    @a.map({ $_ = 3; bound($_) }).eager;
    is @a, [7, 7], 'a sub';
}
{
    my @a = 1, 2;
    @a.map({ $_ = 3; A.bound($_) }).eager;
    is @a, [7, 7], 'a method';
}
{
    my @a = 1, 2;
    @a.map({ $_ = 3; code($_) }).eager;
    is @a, [7, 7], 'a code object';
}
{
    multi two(\x, *@r where { True }) { my $y := x; $y = 7; x }
    my @a = 1, 2;
    @a.map({ $_ = 3; two($_) }).eager;
    is @a, [7, 7], 'a multi';
}
{
    sub in-sub { my @a = 1, 2; @a.map({ $_ = 3; bound($_) }).eager; @a }
    is in-sub(), [7, 7], 'in a routine';
}
{
    sub relay(\q, *@r where { True }) { bound(q); q }
    my @a = 1, 2;
    is @a.map({ $_ = 3; relay($_) }).eager.join, '77', 'handed on to another raw parameter';
    is @a, [7, 7], '... is the element still';
}
{
    sub closes(\x, *@r where { True }) { { x = 4 }; my $c = { x++ }; $c(); x }
    my @a = 1, 2;
    @a.map({ $_ = 3; closes($_) }).eager;
    is @a, [5, 5], 'changed in a closure';
}
{
    sub both(\a, \b, *@r where { True }) { my $y := a; my $z := b; $y = 7; $z = 8; a }
    my @a = 1, 2;
    my $q;
    @a.map({ $_ = 3; $q = 1; both($_, $q) }).eager;
    is @a, [7, 7], 'beside another variable';
    is $q, 8, '... which is its own container';
}
{
    my @a = 1, 2;
    @a.map({ $_ = 3; A.rw($_) }).eager;
    is @a, [7, 7], 'an `is rw` parameter of a method';
}
{
    my @a = [1], [2];
    @a.map({ $_ = [3]; A.push($_) }).eager;
    is-deeply @a, [[3, 7], [3, 7]], 'an assigned array';
}
{
    $_ = 3;
    for 3 { dies-ok { A.bound($_) }, 'a topic without a container stays read-only' }
    is $_, 3, '... and a topic of the same value around it as it is';
}
{
    sub named($_) { A.bound($_) }
    dies-ok { named(3) }, 'so does a read-only parameter `$_`';
}
