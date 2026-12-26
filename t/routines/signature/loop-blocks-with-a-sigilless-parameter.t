use Test;

# A `\a` parameter is the argument's container. A block that only computes with
# it may be handed the value; every other use must still see the container.

plan 41;

my $k = 2;

# Computing with the parameter, over literal lists, arrays and element cells.
is-deeply (1..6).grep(-> \a { a %% $k }).List, (2, 4, 6), 'grep with an operator';
is-deeply (1..6).grep(-> \a { a %% 2 && a > 3 }).List, (4, 6), 'grep with &&';
is-deeply (1, 0).map(-> \a { a || 7 }).List, (1, 7), 'map answering the parameter of a ||';
is-deeply (1, 2, 3).map(-> \a { a %% 2 ?? a + 1 !! a * $k }).List, (2, 3, 6), 'both branches compute';
is-deeply <a bcd ef>.grep(-> \a { a.chars > 1 }).List, <bcd ef>, 'a method of the parameter';
is-deeply ((1, 2), (3, 4)).map(-> \a { a[1] * $k }).List, (4, 8), 'an element of the parameter';
is-deeply ([1, 2], [3, 4, 5]).map(-> \a { a + 0 }).List, (2, 3), 'an array counts its elements';
is-deeply { a => 1, b => 0 }.grep(-> \p { p.value > 0 }).List, (a => 1,), 'pairs';
{
    my @m = 1, 2, 3, 4;
    is-deeply @m.map(-> \a, \b { a * b }).List, (2, 12), 'two parameters';
    is-deeply @m.sort(-> \a, \b { b <=> a }).List, (4, 3, 2, 1), 'sort';
    is @m.max(-> \a { -a }), 1, 'max';
    is @m.first(-> \a { a > 2 }), 3, 'first';
    is-deeply @m.grep(-> \a { a > 1 }).grep(-> \a { a < 4 }).List, (2, 3), 'grep of a grep';
}

# The container shows through.
{
    my @a = 1, 2, 3;
    @a.map(-> \a { a = a * 2 }).eager;
    is-deeply @a, [2, 4, 6], 'a store reaches the array';
    @a.map(-> \a { a })[0] = 9;
    is-deeply @a, [9, 4, 6], 'an answered parameter is the element';
    is-deeply @a.map(-> \a { a.VAR.^name }).List, ('Scalar', 'Scalar', 'Scalar'), '.VAR';
    $_++ for @a.grep(-> \a { a > 4 });
    is-deeply @a, [10, 4, 7], 'grep hands out the elements';
    $_++ for @a.map(-> \a { a > 5 ?? a !! 0 }).grep(* > 0);
    is-deeply @a, [11, 4, 8], 'a branch answers the element';
    my sub bump($x is rw) { $x++ }
    @a.map(-> \a { bump(a) }).eager;
    is-deeply @a, [12, 5, 9], 'an is rw callee writes the element';
    is-deeply (1, 2).map(-> \a { my $z = a; -> { $z + a } }).map({ .() }).List, (2, 4),
        'an inner closure keeps the parameter';
}
throws-like { (-> \a { a = 5 })(3) }, X::Assignment::RO, 'a value cannot be stored into';

# Calls.
{
    my &f = -> \a, \b { a + b * $k };
    my $x = 3;
    is f($x, 4), 11, 'a variable first';
    is f(1, $x), 7, 'a variable second';
    is f(|(1, 2)), 5, 'a slip';
    is (-> Int \a { a + 1 })(4), 5, 'a typed parameter';
    dies-ok { (-> Int \a { a + 1 })("x") }, 'the type is checked';
    dies-ok { (-> \a { a + 1 })(:x(1)) }, 'a named argument is no positional one';
    dies-ok { (-> \a { a + 1 })() }, 'too few arguments';
    dies-ok { (-> \a { a + 1 })(1, 2) }, 'too many arguments';
    is-deeply (-> \a { a.defined })(Nil), False, 'Nil stays Nil';
    is (-> \a { a + 1 })(any(1, 2)), any(2, 3), 'a Junction';
    my $p := Proxy.new(FETCH => { 5 }, STORE => -> $, $v { });
    is (-> \a { a + a })($p), 10, 'a Proxy';
    my &g = -> \a { a = 7 };
    g($x);
    is $x, 7, 'a store reaches the variable';
}

# An operand with code of its own may store into the variable between two reads.
{
    my $x = 3;
    my class N { method Numeric { $x = 50; 1 } }
    my $o = N.new;
    my &g = -> \a { a + $o + a };
    is g($x), 54, 'a captured object writes the variable';
    is $x, 50, '... which keeps the store';
    $x = 3;
    my &h = -> \a, \b { a + b + a };
    is h($x, $o), 54, 'an object argument does';
}

# Names.
{
    my \a = 100;
    is-deeply (1, 2).map(-> \a { a + 1 }).List, (2, 3), 'the parameter shadows an outer term';
    is a, 100, '... which is back afterwards';
    my &r = -> \n { n < 1 ?? 0 !! 1 + r(n - 1) };
    is r(20), 20, 'recursion';
    my &deep = -> \a { -> \b { a + b } };
    is deep(1)(2), 3, 'nested blocks';
    my $a = 5;
    is-deeply (1, 2).map(-> \a { a + $a }).List, (6, 7), 'a scalar of the same name';
}
