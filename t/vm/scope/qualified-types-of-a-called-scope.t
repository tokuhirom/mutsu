use Test;

# `P::I` in a sub means the type of the scope the sub is written in. A block
# that calls the sub may have a `my package P` or a `my class P::I` of its own.

plan 8;

class P::I { method z { 4 } }
my class Q::I { method z { 5 } }

sub class-of-p { P::I.z }
sub class-of-q { Q::I.z }
sub takes-p(P::I $x) { $x.z }
sub takes-q(Q::I $x) { $x.z }
sub returns-p(P::I:D $x --> P::I) { $x }
my &closure = { P::I.z };
my $p = P::I.new;
my $q = Q::I.new;

{
    my package P { our class I { method z { 9 } } }
    my package Q { our class I { method z { 9 } } }
    is class-of-p(), 4, 'a class beside a package of the caller';
    is class-of-q(), 5, 'a my class';
    is takes-p($p), 4, 'as the type of a parameter';
    is takes-q($q), 5, 'a my class as the type of a parameter';
    is returns-p($p).z, 4, 'with a smiley and as a return type';
    is closure(), 4, 'in a closure';
}
{
    my class Q::I { method z { 9 } }
    is class-of-q(), 5, 'a my class beside one of the caller';
    is Q::I.z, 9, 'which the caller itself reads';
}
