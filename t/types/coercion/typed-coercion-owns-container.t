use v6;
use Test;

# A coercion to `Array[T]` or `Hash[T]` builds a container of its own, unless
# the value is one of that type already.

plan 23;

{
    sub f(Array[Int]() $x) { $x.push(5); $x }
    my @o = 1, 2;
    is f(@o).raku, 'Array[Int].new(1, 2, 5)', 'Array[Int]() of an untyped array';
    is-deeply @o, [1, 2], '... leaves that array alone';
    my Int @i = 1, 2; f(@i);
    is @i.elems, 3, 'an Array[Int] is taken as it is';
    is f(1..2).raku, 'Array[Int].new(1, 2, 5)', 'of a Range';
    is f(3).raku, 'Array[Int].new(3, 5)', 'of a single value';
    throws-like { f(['x']) }, X::TypeCheck::Assignment, 'an element of another type';
}
{
    sub f(Array[Int](Array) $x) { $x[0] = 5 }
    my @o = 1, 2; f(@o);
    is-deeply @o, [1, 2], 'Array[Int](Array)';
}
{
    sub f(Array[Int]() :$x) { $x.push(5) }
    my @x = 1, 2; f(:@x); f(x => @x);
    is-deeply @x, [1, 2], 'a named parameter';
}
{
    my @o = 1, 2; my Array[Int]() $x = @o; $x.push(3);
    is-deeply @o, [1, 2], 'a declared variable';
    is $x.raku, 'Array[Int].new(1, 2, 3)', '... holds the coerced array';
    is @o.^name, 'Array', '... and the source keeps its type';
    my Array[Int]() $y; $y = @o; $y.push(3);
    is-deeply @o, [1, 2], 'a later assignment';
}
{
    sub f(Hash[Int]() $x) { $x<z> = 5; $x }
    my %o = a => 1;
    my %r := f(%o);
    is %r.^name, 'Hash[Int]', 'Hash[Int]() of an untyped hash';
    is-deeply %r.sort.List, (a => 1, z => 5), '... has its pairs';
    is-deeply %o, %(a => 1), '... and leaves that hash alone';
    is f((a => 1, b => 2)).elems, 3, 'of a list of pairs';
    is f(Map.new((a => 1))).elems, 2, 'of a Map';
    throws-like { f({a => 'x'}) }, X::TypeCheck::Assignment, 'a value of another type';
}
{
    my Hash[Int]() $x = {a => 1};
    is $x.^name, 'Hash[Int]', 'a variable of Hash[Int]()';
    sub f(--> Hash[Int]()) { {a => 1} }
    is f().^name, 'Hash[Int]', 'a return type of Hash[Int]()';
}
{
    my Int %o = a => 1;
    ok Hash(%o) =:= %o || Hash(%o).WHICH eq %o.WHICH, 'Hash(%h) is that hash';
    is Hash(%o).^name, 'Hash[Int]', '... with its type';
    class H is Hash { }
    is Hash(H.new).^name, 'H', '... and a subclass is a Hash already';
}
