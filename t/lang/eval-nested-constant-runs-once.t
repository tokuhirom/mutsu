use Test;

plan 8;

# a constant in a nested block of an EVAL
{
    our $n = 0;
    EVAL 'for 1..3 { constant C = ++$n; C }';
    is $n, 1, 'a constant in a block of an EVAL is computed once';
}

# a constant whose initializer reads a constant of its own block
{
    is EVAL('{ my constant A = 3; my constant B = A * 60; B }'), 180,
        'a nested constant reads another constant of its block';
    is EVAL('{ my constant A = 3; { my constant B = -> { A * 2 }(); B } }'), 6,
        'a nested constant reads a constant of an outer block';
    is EVAL('my constant A = 3; sub f { my constant B = A * 60; B }; f'), 180,
        'a nested constant reads a constant of the unit';
}

# a constant is set when the program is compiled, also in code that never runs
{
    is EVAL('if 0 { constant NeverA = -9 }; NeverA'), -9, 'a negative number';
    is EVAL('if 0 { constant NeverB = 4 + 5 }; NeverB'), 9, 'a sum';
    is EVAL('if 0 { constant NeverC = 4.succ }; NeverC'), 5, 'a method call';
    is EVAL('sub f { constant NeverD = "ab".uc }; NeverD'), 'AB', 'in a sub that is not called';
}
