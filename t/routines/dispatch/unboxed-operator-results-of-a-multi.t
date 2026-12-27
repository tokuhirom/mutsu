use v6;
use Test;

# What an operator answers for native operands is native, and ranks the native
# candidate first.

plan 13;

{
    multi p(int $a) { "int" }
    multi p(Int $a) { "Int" }
    my int $v = 2;
    is p(-$v + 1), "int", "prefix - in an expression";
    is p(+$v), "Int", 'prefix + answers an Int';
    is p($v gcd 2), "int", 'gcd';
    is p($v lcm 3), "int", 'lcm';
    is p($v +^ 1), "int", '+^';
    is p($v +> 1), "int", '+>';
    is p($v +< 1), "int", '+<';
    is p($v mod 2), "Int", 'mod answers an Int';
}
{
    multi p(num $a) { "num" }
    multi p(Num $a) { "Num" }
    my num $v = 2e0;
    is p(-$v * 2e0), "num", "* of nums";
    is p($v ** 2e0), "Num", '** of nums answers a Num';
}
{
    multi q(int $a, int $b) { "int int" }
    multi q(Int $a, Int $b) { "Int Int" }
    my int $i = 1;
    my $f = &q;
    is $f($i, $i), "int int", 'through a code variable';
    is $f($i, 1), "int int", '... with a literal';
    is $f(1, 1), "Int Int", '... literals alone are Ints';
}
