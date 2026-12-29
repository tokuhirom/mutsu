use Test;

plan 55;

# An `@x`/`%x` parameter of a built-in element type, given a container that
# declares the same type, and every other argument.

my Int @I = 1, 2, 3;
my int @i = 1, 2, 3;
my num @n = 1e0, 2e0;
my Str @s = <a b>;
my Int %h = a => 1, b => 2;
my @u = 1, 2, 3;

{
    sub f(Int @x) { @x.sum }
    is f(@I), 6, 'Int @x';
    is (f(@I) for ^50).sum, 300, '... on every call';
    sub g(int @x, $k) { @x[$k] }
    is g(@i, 1), 2, 'int @x and a scalar';
    sub h(num @x) { @x[0] + @x[1] }
    is-deeply h(@n), 3e0, 'num @x';
    sub j(Str @x) { @x.join }
    is j(@s), 'ab', 'Str @x';
    sub k(Int %x) { %x<a> + %x<b> }
    is k(%h), 3, 'Int %x';
    sub m(Int @x, Int %y, :$z = 1) { @x.elems + %y.elems + $z }
    is m(@I, %h), 6, 'two of them and a named one';
    is m(@I, %h, z => 5), 10, '... which is given';
}

{
    my Int @a = 1, 2;
    sub st(Int @x) { @x[0] = 9; @x.push(7); @x[1]++ }
    st(@a);
    is-deeply @a.List, (9, 3, 7), 'a store reaches the caller';
    sub as(Int @x) { @x = 4, 5 }
    as(@a);
    is-deeply @a.List, (4, 5), '... and an assignment';
    sub bad(Int @x) { @x[0] = 'no' }
    throws-like { bad(@a) }, X::TypeCheck, 'a store of another type dies';
    sub badp(Int @x) { @x.push('no') }
    throws-like { badp(@a) }, X::TypeCheck, '... by push too';
    sub bada(Int @x) { @x = 'a', 'b' }
    throws-like { bada(@a) }, X::TypeCheck, '... and by assignment';
    is-deeply @a.List, (4, 5), '... and changes nothing';
    sub of(Int @x) { @x.of }
    is-deeply of(@a), Int, '.of';
    my int8 @b = 1, 2;
    sub wr(int8 @x) { @x[0] = 200; @x[0] }
    is wr(@b), -56, 'a sized native element wraps';
    my Int %g = a => 1;
    sub hs(Int %x) { %x<b> = 2; %x<a>++ }
    hs(%g);
    is-deeply %g.sort.map(*.value).List, (2, 2), 'a store into a hash';
    sub hb(Int %x) { %x<c> = 'no' }
    throws-like { hb(%g) }, X::TypeCheck, '... of another type dies';
}

{
    sub f(Int @x) { 1 }
    sub g(int @x) { 1 }
    dies-ok { &f(@u) }, 'an untyped array does not bind to Int @x';
    dies-ok { &f(@s) }, '... nor one of another type';
    dies-ok { &f((1, 2)) }, '... nor a list';
    dies-ok { &f([1, 2]) }, '... nor an array literal';
    dies-ok { &f(%h) }, '... nor a hash';
    dies-ok { &f(3) }, '... nor a number';
    dies-ok { &f() }, '... nor nothing';
    dies-ok { &f(@I, 1) }, '... nor one argument too many';
    dies-ok { &g(@I) }, 'an Int array does not bind to int @x';
    is f(Array[Int].new(1, 2)), 1, 'an Array[Int] binds';
    is g(array[int].new(1, 2)), 1, 'an array[int] binds';
    throws-like { f(@u) }, X::TypeCheck::Binding::Parameter, 'the type of the error';
    my &c = &f;
    is c(@I), 1, 'through a code variable';
    dies-ok { &c(@u) }, '... with an array of another type';
    my subset Pos of Int where * > 0;
    my Pos @p = 1, 2;
    is f(@p), 1, 'an array of a subset of Int binds';
    sub nm(Numeric @x) { 2 }
    is nm(@I), 2, 'an Int array binds to Numeric @x';
}

{
    my int8 @b = 1,;
    my num @n = 1e0,;
    my Num @N = 1e0,;
    my str @t = 'a',;
    sub si(int @x) { 1 }
    sub sn(num @x) { 1 }
    sub ss(str @x) { 1 }
    dies-ok { &si(@b) }, 'an int8 array does not bind to int @x';
    dies-ok { &sn(@N) }, 'a Num array does not bind to num @x';
    dies-ok { &ss(@s) }, 'a Str array does not bind to str @x';
    is ss(@t), 1, 'a str array does';
    sub bi(Int @x) { 1 }
    sub bn(Num @x) { 1 }
    is bi(@b) + bn(@n), 2, 'a native array binds to the boxed type';
    use NativeCall;
    my long @l = 1,;
    sub sl(long @x) { 1 }
    is sl(@l), 1, 'an array of a C-width type binds to that type';
}

{
    my @x = 'a', 'b';
    my Str @y = 'c';
    sub f(Int @x) { @x[0] = 5; inner() }
    sub inner { @x[0] = 'z'; @x[0] }
    my Int @a = 1;
    is f(@a), 'z', 'the type stays off a variable of the same name outside';
    sub g(Int @y) { @y[0] = 6; @y[0] }
    is g(@a), 6, '... and that one off the parameter';
    @y[0] = 'd';
    is @y[0], 'd', '... which stays as it is';
    sub deep(Int @x, $n) { $n ?? deep(@x, $n - 1) !! @x.elems }
    is deep(@a, 5), 1, 'in a recursive sub';
    sub cl(Int @x) { my &c = { @x.push(3); @x.elems }; c() }
    is cl(@a), 2, 'captured by a closure';
}

{
    multi mm(Int @x) { 'Int' }
    multi mm(Str @x) { 'Str' }
    multi mm(int @x) { 'int' }
    multi mm(@x) { 'any' }
    is (mm(@I), mm(@s), mm(@i), mm(@u)).join(' '), 'Int Str int any', 'a multi chooses by the element type';
    class A {
        has Int @.a = 1, 2;
        method m(Int @x) { @x[0] = 8; @x.elems }
        method n(int @x, $k) { @x[$k] }
        method h(Int %x) { %x<a> }
        method own { self.m(@!a) }
        method b(Int @x) { @x[0] = 'no' }
    }
    my Int @a = 1, 2;
    is A.m(@a), 2, 'in a method';
    is @a[0], 8, '... a store reaches the caller';
    is A.n(@i, 2), 3, '... a native array';
    is A.h(%h), 1, '... a hash';
    my $o = A.new;
    is $o.own, 2, '... an array attribute';
    is $o.a[0], 8, '... which it changes';
    dies-ok { A.m(@u) }, '... an untyped array does not bind';
    throws-like { A.b(@a) }, X::TypeCheck, '... a store of another type dies';
}

{
    sub f(Int @x) { @x.VAR.name ~ ' ' ~ @x.WHAT.^name }
    is f(@I), '@I Array[Int]', 'the name and the type of the container';
}
