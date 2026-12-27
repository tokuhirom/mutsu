use Test;

# A `my subset` spelled like a native type is the program's own type in the
# methods of a class, and only in the scope that declares it (#24875).

plan 13;

{
    my subset int8 of Int where -128 <= * <= 127;
    class Outside {
        multi method pick(int8 $x) { 'own' }
        multi method pick($x) { 'any' }
    }
    is (Outside.pick(300), Outside.pick(3)), <any own>, 'a subset around the class';
}

class Inside {
    my subset int8 of Int where -128 <= * <= 127;
    multi method pick(int8 $x) { 'own' }
    multi method pick($x) { 'any' }
    method copied(int8 $a is copy) { $a = 300; $a }
    method variable { my int8 $b = 3; $b = 300; $b }
}
is (Inside.pick(300), Inside.pick(3)), <any own>, 'a subset of the class body';
is Inside.copied(4), 300, 'an `is copy` parameter holds what the base type does';
throws-like { Inside.variable }, X::TypeCheck::Assignment, 'a variable refuses other values';

class Native {
    has int8 $.x = 300;
    multi method pick(int8 $x) { 'native' }
    multi method pick(Int $x) { 'boxed' }
}
is Native.new.x, 44, 'an attribute of another class is native';
my int8 $native = 300;
is $native, 44, 'so is a variable after the scope';
is Native.pick($native), 'native', 'and a parameter, for a native argument';
is Native.pick(3), 'boxed', 'which a boxed argument does not choose';
sub wrapped(int8 $x) { $x }
is wrapped(300), 44, 'a parameter of a sub wraps';

# Code outside the scope means the native type also when the scope calls it.
sub outer-array { my int8 @a = 300, 1; @a }
{
    my subset int8 of Int where -128 <= * <= 127;
    is wrapped(300), 44, 'a parameter of a sub the scope calls is native';
    is Native.new.x, 44, 'so is an attribute';
    is outer-array(), '44 1', 'and an array element';
    my int8 $own = 3;
    is Native.pick($own), 'boxed', 'a variable of the subset holds a boxed value';
}
