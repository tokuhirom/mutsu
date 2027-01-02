use Test;
use nqp;

plan 9;

# A closure that assigns to an attribute writes the object's own container.
class B {
    has $.r is rw = False;
    has $!d = 1;
    method m { -> { $!r = $!d = 3; Nil } }
    method both { "$!r $!d" }
}
{
    my $b = B.new;
    my &x = $b.m;
    $b.r = 9;
    x();
    is $b.both, '3 3', 'a chained assignment to two attributes in a closure';
    $b.r = 9;
    is $b.both, '9 3', 'the two attributes are not one container afterwards';
}

class D {
    has $!v = 1;
    has $.w is rw = 2;
    method bind { $!v := $!w }
    method set { my &c = { $!v = 7 }; c(); $!w }
    method copy { my &c = { $!w = $!v; $!v = 8 }; c(); $!w }
}
is D.new.set, 2, 'an unbound attribute';
{
    my $d = D.new;
    $d.bind;
    is $d.set, 7, 'a bound attribute writes through from a closure';
}
is D.new.copy, 1, 'an attribute assigned from another one takes the value';

# `nqp::decont` of an itemized list gives the list.
{
    my $list = (1, 2, 3);
    my @a = nqp::decont($list);
    is @a.elems, 3, 'the decontainerized list fills an array';
}

# The type of the program's variable is not that of a routine's.
our Str @v;
sub assigned { my @v = 64; my &c = { @v = 75, 1; @v.raku }; c() }
sub bound    { my @v; @v := [64]; my &c = { @v = 75, 1; @v.raku }; c() }
sub typed    { my Int @v = 64; my &c = { @v[0] = 2; @v = 4, 5; @v.raku }; c() }
is assigned(), '[75, 1]', 'an untyped array beside a typed one of the program';
is bound(), '[75, 1]', 'so is a bound one';
is typed(), 'Array[Int].new(4, 5)', 'a typed one keeps its own type';
