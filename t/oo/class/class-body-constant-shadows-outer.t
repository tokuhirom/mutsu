use Test;

# A constant of a class or role body hides an outer one of the same name in
# every statement of the body (ADR-23781).

plan 9;

constant K = 'outer';
my %got;

class C {
    constant K = 'inner';
    %got<direct> = K;
    %got<closure> = { K }();
    %got<string> = "{K}";
    has $.x = K;
    method m { K }
}
is %got<direct>, 'inner', 'a statement of the body';
is %got<closure>, 'inner', 'a closure';
is %got<string>, 'inner', 'an interpolated block';
is C.new.x, 'inner', 'the default of an attribute';
is C.m, 'inner', 'a method';
is C::K, 'inner', 'the qualified name';
is K, 'outer', 'the outer constant is untouched';

role R {
    my constant K = 'role';
    has $.x = K;
    method m { K }
}
class D does R { }
is D.new.x, 'role', 'the default of a role attribute';
is D.m, 'role', 'a role method';
