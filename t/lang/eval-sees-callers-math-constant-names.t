use Test;

# An outer `my \pi` or `constant e` is what the name means in an EVAL string,
# as it is outside of one, not the number (#24254).

plan 7;

{
    my \pi = 3;
    is EVAL('pi'), 3, 'a sigilless `pi`';
    is EVAL('sub g { pi }; g'), 3, '... in a sub of the string';
    is EVAL('tau'), tau, 'another constant keeps its value';
}
{
    my constant e = 4;
    is EVAL('e'), 4, 'a constant `e`';
}
sub f(\tau) { EVAL 'my &c = { tau }; c()' }
is f(5), 5, 'a parameter `tau`';
is EVAL('pi'), pi, 'the number after the block';
is EVAL('my \pi = 6; pi'), 6, 'a declaration of the string itself';
