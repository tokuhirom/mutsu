use v6;
use Test;

# A native variable or element read through another name is still a native
# argument, so `multi b(int)` takes it before `multi b(Int)` (#23866).

plan 36;

multi b(int $x) { "int" }
multi b(Int $x) { "Int" }

my int $n = 1;
my int @n = 1, 2;

{
    my $m := $n;
    is b($m), 'int', 'a name bound to a native variable';
    my $k := $m;
    is b($k), 'int', 'and one bound to that name';
    my \t = $n;
    is b(t), 'int', 'a sigilless name';
    my \u := $n;
    is b(u), 'int', 'also with :=';
    my $e := @n[0];
    is b($e), 'int', 'a name bound to an element';
    my $c = { b($m) };
    is $c(), 'int', 'in a closure';
    { my $m = 3; is b($m), 'Int', 'a variable that shadows the name is boxed' }
    is b($m), 'int', 'and the name is native again after it';
    my $i = 4;
    $m := $i;
    is b($m), 'Int', 'until it is bound to a boxed variable';
    my $p = -> $m { b($m) };
    is $p($n), 'Int', 'a parameter copies its argument';
}

{
    is @n.map({ b($_) }).join(' '), 'int int', 'the topic of .map';
    is @n.map(-> \x { b(x) }).join(' '), 'int int', 'a raw parameter of .map';
    is @n.map(-> $x { b($x) }).join(' '), 'Int Int', 'a plain parameter';
    is @n.grep({ b($_) eq 'int' }).elems, 2, 'the topic of .grep';
    is @n.first({ b($_) eq 'int' }), 1, 'and of .first';
    is @n.map({ b($_ + 1) }).join(' '), 'Int Int', 'arithmetic on the topic is boxed';
    is @n.map({ (3, 4).map({ b($_) }).join }).join(' '), 'IntInt IntInt', 'the topic of a block inside';
    is @n.map({ my $y = $_; b($y) }).join(' '), 'Int Int', 'a copy';
    is (1, 2).map({ b($n) }).join(' '), 'int int', 'a native variable around the block';
    is (0, 1).map({ b(@n[$_]) }).join(' '), 'int int', 'and an element';
    is (1, 2).map({ b($n + 1) }).join(' '), 'int int', 'and arithmetic on it';
}

sub each-of(&loop) { my @seen; loop(@seen); @seen.join(' ') }

{
    is each-of(-> @s { for @n { @s.push(b($_)) } }), 'int int', 'the topic of for';
    is each-of(-> @s { for @n -> \x { @s.push(b(x)) } }), 'int int', 'a raw loop parameter';
    is each-of(-> @s { for @n <-> $x { @s.push(b($x)) } }), 'int int', 'a writable one';
    is each-of(-> @s { for @n -> $x { @s.push(b($x)) } }), 'Int Int', 'a plain one';
    is each-of(-> @s { for @n.values { @s.push(b($_)) } }), 'int int', '.values';
    is each-of(-> @s { my @b := @n; for @b { @s.push(b($_)) } }), 'int int', 'a bound array';
    is each-of(-> @s { for @n { given 5 { @s.push(b($_)) } } }), 'Int Int', 'the topic of a block inside';
    is each-of(-> @s { my Int @i = 1, 2; for @i { @s.push(b($_)) } }), 'Int Int', 'a boxed array';
}

is (do given $n { b($_) }), 'int', 'the topic of given';
is (do given $n -> \x { b(x) }), 'int', 'and its raw parameter';

{
    multi f(num $x) { "num" }
    multi f(Num $x) { "Num" }
    multi f(str $x) { "str" }
    multi f(Str $x) { "Str" }
    my num @f = 1e0, 2e0;
    is @f.map({ f($_) }).join(' '), 'num num', 'a num array';
    my str @t = <a b>;
    is @t.map({ f($_) }).join(' '), 'str str', 'a str array';
    my class A { multi method b(int $x) { "int" }; multi method b(Int $x) { "Int" } }
    is @n.map({ A.b($_) }).join(' '), 'int int', 'a multi method';
}

{
    multi g(int $x) { "int" }
    multi g(Int $x) { "Int" }
    my $c = {
        is (3, 4).map({ g($_) }).join(' '), 'Int Int', 'boxed topics in a called block';
        is @n.map({ g($_) }).join(' '), 'int int', 'and native ones after them';
    };
    $c();
}
