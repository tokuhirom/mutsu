use Test;

# A `my sub` is a new clone for each run of the scope that declares it, with a
# `state` of its own (#25991).

plan 14;

{
    sub mk { my sub h { state $n = 0; ++$n }; sub { h() } }
    my &f = mk();
    is f() ~ f(), '12', 'a closure that calls the sub counts';
    my &g = mk();
    is g() ~ f(), '13', 'the closure of another call counts on its own';
}
{
    sub mk($x) { my sub h { state $n = $x; ++$n }; h(); &h }
    my &a = mk(1);
    is a() ~ a(), '34', 'a call by name and the code object share the state';
    my &b = mk(5);
    is b() ~ a(), '75', 'the initializer runs for each clone';
}
{
    sub mk { my sub h { state $n = 0; ++$n }; &h }
    my &f = mk();
    is f() ~ f(), '12', 'a code object that reads nothing of its scope';
    my &g = mk();
    is g() ~ f(), '13', '... counts on its own';
}
{
    sub mk { my sub h { once @*seen.push('o'); 1 }; sub { h() } }
    my @*seen;
    my &f = mk();
    f(); f();
    my &g = mk();
    g(); f();
    is @*seen.elems, 2, '`once` runs once for each clone';
}
{
    sub mk { my sub h { ++$ }; sub { h() } }
    my &f = mk();
    f();
    my &g = mk();
    is g() ~ f(), '12', 'an anonymous state variable';
}
{
    sub mk { my sub h { state @n; @n.push(1); @n.elems }; my sub k { h() }; &k }
    my &f = mk();
    f();
    my &g = mk();
    is g() ~ f(), '12', 'through a sibling sub';
}
{
    sub mk {
        my sub h($d) { state $n = 0; ++$n; h($d - 1) if $d; $n }
        &h
    }
    my &f = mk();
    is f(3), 4, 'a recursive sub keeps one state';
    my &g = mk();
    is g(1) ~ f(0), '25', '... for each clone';
}
{
    sub mk { my sub h { state $n = 0; ++$n }; my &k = &h.clone; h(); k(); k() ~ h() }
    is mk() ~ mk(), '2222', 'a clone of the code object counts apart from it';
}
{
    my @s = (1..2).map({ my sub h { state $n = 0; ++$n }; sub { h() } });
    is @s[0]() ~ @s[0]() ~ @s[1](), '121', 'a sub declared in a block';
}
{
    sub h { state $n = 0; ++$n }
    my &f = &h;
    is f() ~ h() ~ &h(), '123', 'a sub declared once has one state';
}
