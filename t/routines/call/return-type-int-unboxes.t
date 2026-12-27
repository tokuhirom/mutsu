use v6;
use Test;

# A routine whose return type is a native type answers the unboxed value.

plan 16;

{
    sub f($p --> int) { $p }
    is f(True).raku, '1', 'a Bool becomes its number';
    is f(False).raku, '0', 'and False becomes 0';
    is f(<3>).raku, '3', 'an allomorph loses its string';
    is f(300).raku, '300', 'an Int stays';
}
{
    enum E <a b>;
    sub f(--> int) { b }
    is f().raku, '1', 'an enum value becomes its number';
}
{
    my class A is Int { }
    sub f(--> int) { A.new(3) }
    is f().^name, 'Int', 'an object of a subclass becomes a plain Int';
}
{
    class M {
        method tail($p --> int)     { $p }
        method explicit($p --> int) { return $p }
    }
    is M.tail(True).raku, '1', 'a method unboxes the value of a variable';
    is M.explicit(True).raku, '1', 'also one that it returns explicitly';
}
{
    multi g(Int $p --> int) { $p }
    multi g($p --> int)     { $p }
    is g(True).raku, '1', 'a multi does so as well';
}
{
    sub narrow(--> int8) { 300 }
    is narrow(), 300, 'the width of the type does not matter';
    sub big(--> int) { 2 ** 70 }
    dies-ok { big() }, 'an integer that no machine integer holds is refused';
}
{
    my $block = -> --> int { True };
    is $block().raku, 'Bool::True', 'a block only checks its value';
    sub rw(--> int) is rw { my $x = True; $x }
    is rw().raku, 'Bool::True', 'and so does an `is rw` routine';
}
{
    sub nil(--> int) { Nil }
    ok nil() === Nil, 'Nil stays Nil';
    sub failing(--> int) { fail 'no' }
    my $answer = failing();
    isa-ok $answer, Failure, 'a Failure stays a Failure';
    $answer.so;
    sub loops(int $n --> int) { $n > 0 }
    my int $sum = 0;
    $sum += loops($_) for ^200;
    is $sum, 199, 'in a loop as well';
}
