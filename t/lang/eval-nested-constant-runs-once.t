use Test;

plan 1;

# a constant in a nested block of an EVAL
{
    our $n = 0;
    EVAL 'for 1..3 { constant C = ++$n; C }';
    is $n, 1, 'a constant in a block of an EVAL is computed once';
}
