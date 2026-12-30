use Test;

plan 21;

# `e //= 4` is `e // (e = 4)`: nothing is stored when the term keeps its value.

{
    my \e = 5;
    lives-ok { e //= 4 }, '`//=` keeps a value without a store';
    lives-ok { e ||= 4 }, '`||=` too';
    lives-ok { e or= 4 }, '`or=` too';
    lives-ok { e orelse= 4 }, '`orelse=` too';
    is e, 5, 'the term is what it was';
    dies-ok { e &&= 4 }, 'a store into a value dies';
}
{
    my \e = Any;
    my &c = { e &&= 4; e };
    is-deeply c(), Any, '`&&=` keeps a type object';
}
{
    constant K = 5;
    lives-ok { K //= 4 }, 'a constant';
}

# A term bound to a container stores into it, a parameter like a variable.
{
    sub f(\a) { a //= 4; a }
    my $x;
    is f($x), 4, 'a raw parameter';
    is $x, 4, '... writes the variable of the caller';
    is f(3), 3, 'a value that is kept';
}
{
    sub f(\a) { my &g = { a ||= 4 }; g(); a }
    my $x = 0;
    is f($x), 4, 'a raw parameter in a closure';
    is $x, 4, '... writes the variable of the caller';
}
{
    sub f(\a) { (a //= 4) += 1; a }
    my $x = 7;
    is f($x), 8, 'the answer is the container';
    is $x, 8, '... of the caller';
}
{
    sub f(\a) { a //= 4 }
    my @a;
    f(@a[1]);
    is-deeply @a, [Any, 4], 'a missing element is created';
}
{
    my @a = Any, 2;
    @a.map(-> \a { a //= 4 }).eager;
    is-deeply @a, [4, 2], 'a block parameter';
}
{
    my \a = my @z;
    a ||= 1, 2;
    is-deeply @z, [1], 'an array';
}

# A type object is no container.
{
    class C { }
    dies-ok { C //= 4 }, 'a store into a type object dies';
    lives-ok { C &&= 4 }, 'one that is kept does not';
    is-deeply C, C, '... and is the type object still';
}
