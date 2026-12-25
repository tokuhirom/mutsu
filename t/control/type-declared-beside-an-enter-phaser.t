use v6;
use Test;

# An ENTER phaser, or a trait applied to a variable, in a scope that declares
# the type of one of its variables (#23927).

plan 14;

multi sub trait_mod:<is>(Variable:D $v, :$injected!) { }

{
    my class C1 { method v { 3 } }
    my C1 $c is injected;
    is-deeply $c, C1, 'a trait on a variable of a lexical class';
}
{
    my class C1 { method v { 3 } }
    my C1 $c;
    ENTER { $c = C1.new }
    is $c.v, 3, 'ENTER builds an object of the class below it';
}
sub f { my class C1 { has $.x }; my C1 $c; ENTER { $c = C1.new(x => 4) }; $c.x }
is f(), 4, '... in a routine';
is f(), 4, '... called again';
{
    my subset P of Int where * > 0;
    ENTER { pass 'ENTER beside a subset' }
    my P $c = 3;
    dies-ok { $c = -1 }, 'the subset still checks';
}
{
    my enum E <a b>;
    ENTER { 1 }
    my E $c = a;
    is $c, 'a', 'an enum';
}
{
    my role R { method r { 4 } }
    my class D does R { }
    my D $c;
    ENTER { $c = D.new }
    is $c.r, 4, 'a role and a class that does it';
}
{
    my $x = 4;
    my class C1 { method v { $x } }
    ENTER { 1 }
    my C1 @a = C1.new;
    is @a[0].v, 4, 'the class still sees the variable before it';
    is @a.of.^name, 'C1', 'an array of the class';
}
is EVAL('my class C1 { has $.x }; my C1 $c; ENTER { $c = C1.new(x => 1) }; $c.x'), 1, 'in an EVAL';
my @seen;
for ^2 { my class C1 { has $.x }; my C1 $c; ENTER { $c = C1.new(x => 1) }; @seen.push($c.x) }
is @seen, '1 1', 'in a loop';
{
    my class C1 { }
    my C1 $c;
    my $early;
    BEGIN { $early = $c }
    ENTER { 1 }
    is-deeply $early, C1, 'read at BEGIN time';
    is-deeply $c, C1, '... and at run time';
}
