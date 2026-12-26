use Test;

plan 12;

# An `is rw` parameter writes into the caller's variable, which wraps what it is
# given to its own width, whatever the parameter's type (#24581).
{
    sub f(int $x is rw) { $x = 400; $x }
    my int8 $i = 3;
    is f($i), -112, 'an int parameter reads what an int8 variable holds';
    is $i, -112, '... and the variable is wrapped';
    is f($i), -112, 'a second call with the same variable';
    my int $w = 3;
    is f($w), 400, 'an int variable takes the value whole';
}
{
    sub f(int $x is rw) { $x++ }
    my int8 $i = 127;
    f($i);
    is $i, -128, 'an increment';
}
{
    sub f(int $x is rw) { $x = 70000 }
    my int16 $i = 3;
    f($i);
    is $i, 4464, 'an int16 variable';
}
{
    sub f(num $x is rw) { $x = 0.1e0 }
    my num32 $i = 3e0;
    f($i);
    is $i, 0.10000000149011612e0, 'a num32 variable';
}
{
    sub f(int $x is rw) { $x = 400 }
    sub g() { my int8 $i = 3; f($i); $i }
    is g(), -112, 'a variable of another routine';
    sub h(int $y is rw) { f($y); $y }
    my int8 $z = 3;
    is h($z), -112, 'a parameter passed on';
    is $z, -112, '... wraps in the variable';
}
{
    my class A { method f(int $x is rw) { $x = 400; $x } }
    my int8 $i = 3;
    is A.f($i), -112, 'a method';
    my &f = -> int $x is rw { $x = 400; $x };
    is f($i), -112, 'a pointy block';
}
