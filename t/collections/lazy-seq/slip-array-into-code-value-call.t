use Test;
plan 19;

# `&g(|@a)`: an array spread into the arguments of a call of a code value.
sub each-call(&g, @p, $n = 3) { my @r; for ^$n { @r.push: &g(|@p) }; @r }

is-deeply each-call(-> $x { $x }, [3]), [3, 3, 3], 'one element, one parameter';
is-deeply each-call(-> $x, $y { "$x$y" }, [1, 2]), ['12', '12', '12'], 'two elements';
is-deeply each-call(-> { 7 }, []), [7, 7, 7], 'no elements';
is-deeply each-call(-> *@r { @r.elems }, [1, 2, 3]), [3, 3, 3], 'a slurpy parameter';
is-deeply each-call({ $_ * 2 }, [4]), [8, 8, 8], 'a bare block';
dies-ok { each-call(-> $x { $x }, [1, 2]) }, 'too many elements';
dies-ok { each-call(-> $x { $x }, []) }, 'too few elements';

# A Pair in an array is a positional argument, one in a hash a named one.
is-deeply each-call(-> $x { $x.WHAT.^name }, [(a => 1),]), ['Pair' xx 3], 'a Pair element is positional';
sub with-hash(&g, %h) { my $r; for ^3 { $r = &g(|%h) }; $r }
is with-hash(-> :$a { "a=$a" }, { a => 1 }), 'a=1', 'a hash gives named arguments';
is-deeply each-call(-> $x { $x.elems }, [[1, 2],]), [2, 2, 2], 'a nested array stays one argument';

# The parameter's container.
{
    my @a = 1, 2;
    sub bump(&g) { for ^3 { &g(|@a) } }
    bump(-> $x is rw, $y { $x++ });
    is-deeply @a, [4, 2], 'is rw writes to the element';
    bump(-> $x is copy, $y { $x++ });
    is-deeply @a, [4, 2], '... and is copy does not';
    dies-ok { bump(-> $x, $y { $x = 1 }) }, 'a plain parameter is read-only';
}
{
    my $v = 5;
    my @a; @a[0] := $v;
    is-deeply each-call(-> $x { $x }, @a), [5, 5, 5], 'an element bound to a variable is passed by value';
}

# Other things that spread.
is-deeply each-call(-> $x, $y { $x + $y }, (1, 2)), [3, 3, 3], 'a List';
sub other(&g, $p) { my $r; for ^3 { $r = &g(|$p) }; $r }
is other(-> $x, $y { "$x $y" }, 1..2), '1 2', 'a Range';
is other(-> $x { $x }, 9), 9, 'a single value';
my int @n = 1, 2;
is other(-> $x, $y { $x + $y }, @n), 3, 'a native array';
sub mixed(&g, @p) { my $r; for ^3 { $r = &g(0, |@p, 9) }; $r }
is mixed(-> *@r { @r.join(' ') }, [1, 2]), '0 1 2 9', 'beside other arguments';
