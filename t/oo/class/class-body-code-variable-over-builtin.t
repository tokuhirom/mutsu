use Test;

# A `my &name` of a class body is what the later statements of the body call,
# also when a built-in routine has the name (ADR-23781).

plan 3;

my %got;

class A {
    my &get = { 'mine' };
    %got<statement> = get();
    %got<closure> = { get() }();
    method m { get() }
}
is %got<statement>, 'mine', 'a call in a statement of the body';
is %got<closure>, 'mine', 'in a closure';
is A.m, 'mine', 'in a method';
