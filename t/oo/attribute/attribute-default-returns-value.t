use v6;
use Test;

# The default of an attribute is a method: `return` leaves it with a value.

plan 14;

{
    my class A { has $.x = do { return 4; 5 } }
    is A.new.x, 4, 'return in a do block';
    is A.new(x => 1).x, 1, 'a given value runs no default';
}
{
    my class A { has @.x = do { return (4, 5) } }
    is-deeply A.new.x, [4, 5], 'the value of an @ attribute';
}
{
    my class A { has $.x = { return 4 }() }
    is A.new.x, 4, 'return in a block the default calls';
}
{
    my class A { has $.x = EVAL('return 4') }
    is A.new.x, 4, 'return in an EVAL';
}
{
    my class A { has Int $.x = do { return 'a' } }
    throws-like { A.new }, X::TypeCheck::Assignment, 'the value is checked';
}
{
    my class A { has $.x is rw = do { return-rw my $ = 4 } }
    my $a = A.new;
    $a.x = 5;
    is $a.x, 5, 'return-rw';
}
{
    my $n = 3;
    my class A {
        has $.y = 2;
        has $.x = do { return $!y + $n };
        has $.z = do { return self.y * 10 };
    }
    is A.new.x, 5, 'the default reads an attribute and a variable around the class';
    is A.new(y => 7).z, 70, 'and self';
}
{
    my role R[$t] { has $.x = do { return $t + 1 } }
    my class A does R[4] { }
    is A.new.x, 5, 'in a parametric role';
}
{
    sub f { my class A { has $.x = do { return 4 } }; A.new.x + 1 }
    is f(), 5, 'the routine around the class goes on';
}
{
    my class A { has $.x = sub { return 6 }() + 1 }
    is A.new.x, 7, 'return of a sub in the default leaves that sub';
}

sub default($x = do { return 4 }) { $x + 1 }
throws-like { default() }, X::ControlFlow::Return,
    message => 'Attempt to return outside of any Routine', 'the default of a parameter is no routine';
sub constraint($x where { return True }) { $x + 1 }
throws-like { constraint(1) }, X::ControlFlow::Return,
    message => 'Attempt to return outside of any Routine', 'nor is its constraint';
