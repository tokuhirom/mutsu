use Test;

# A callback or loop parameter that binds the element's container
# (`\x`, `|c`, `$x is raw`) writes the array's element (#23190).

plan 33;

{
    my @a = 1, 2;
    is-deeply @a.map(-> \x { x = 7 }).List, (7, 7), 'a sigilless .map parameter can be assigned';
    is-deeply @a, [7, 7], '... and writes the array';
}
{
    my @a = 1, 2;
    @a.map(-> Int \x { x = x + 1 }).eager;
    is-deeply @a, [2, 3], 'a typed sigilless .map parameter writes the array';
}
{
    my @a = 1, 2, 3, 4;
    @a.map(-> \x, \y { (x, y) = (y, x) }).eager;
    is-deeply @a, [2, 1, 4, 3], 'two sigilless .map parameters write their elements';
}
{
    my @a = 1, 2;
    @a.map(-> \x { my $r := x; $r = 4 }).eager;
    is-deeply @a, [4, 4], 'a variable bound to the parameter writes the array';
}
{
    my @a = 1, 2;
    sub inc($n is rw) { $n++ }
    @a.map(-> \x { inc(x) }).eager;
    is-deeply @a, [2, 3], 'an is rw callee writes the array through the parameter';
}
{
    my @a = 1, 2;
    is @a.map(-> \x { x.VAR.^name }).join(' '), 'Scalar Scalar', 'the parameter names a Scalar';
}
{
    my @a = 1, 2;
    @a.map(-> |c { c[0] = 7 }).eager;
    is-deeply @a, [7, 7], 'the capture of a .map callback holds the container';
}
{
    my Int @a = 1, 2;
    throws-like { @a.map(-> \x { x = 'a' }).eager }, X::TypeCheck::Assignment,
        "the element's type constraint is checked";
    is-deeply @a.List, (1, 2), '... and nothing is written';
}
{
    my @a = 1, 2, 3;
    @a[1]:delete;
    is @a.map(-> \x { x // 'none' }).join(' '), '1 none 3', 'a body that reads sees the values';
    nok @a[1]:exists, '... and a hole stays a hole';
}
dies-ok { (1, 2).map(-> \x { x = 7 }).eager }, "a List's value has no container to write";

{
    my @a = 1, 2;
    for @a -> $x is raw { $x = 7 }
    is-deeply @a, [7, 7], 'an is raw loop parameter writes the array';
}
{
    my @a = 1, 2, 3, 4;
    for @a -> $x is raw, $y { $x = $y }
    is-deeply @a, [2, 2, 4, 4], '... with a second parameter';
}
{
    my @a = 1, 2;
    for @a.reverse -> $x is raw { $x = $x * 10 }
    is-deeply @a, [10, 20], '... through .reverse';
}
{
    my %h = a => 1;
    for %h.values -> $x is raw { $x = 7 }
    is-deeply %h, %(a => 7), '... through .values';
}
{
    my ($p, $q) = 1, 2;
    for $p, $q -> $x is raw { $x = 7 }
    is-deeply ($p, $q), (7, 7), '... over a list of variables';
}
{
    my @seen;
    for 1, 2 -> $x is raw { @seen.push($x) }
    is-deeply @seen, [1, 2], 'an is raw loop parameter takes a value';
    lives-ok { for ^2 -> $x is raw { @seen.push($x) } }, '... of a Range too';
    dies-ok { for 1, 2 -> $x is raw { $x = 7 } }, '... that cannot be assigned';
    dies-ok { for ^2 -> $x is raw { $x = 7 } }, '... nor can one of a Range';
    is-deeply @seen, [1, 2, 0, 1], 'all values were seen';
}

{
    my @a = 1, 2;
    for @a -> |c { c[0] = 7 }
    is-deeply @a, [7, 7], 'the capture of a loop holds the container';
    dies-ok { for 1, 2 -> |c { c[0] = 7 } }, '... and a value when there is none';
}
{
    my @a = 1, 2;
    for @a -> \x { my \c = \(x); c[0] = 8 }
    is-deeply @a, [8, 8], '\(x) captures the container the term names';
    my $y = 5;
    sub f(\x) { my \c = \(x); c[0] = 6 }
    f($y);
    is $y, 6, '... of a routine parameter too';
    dies-ok { f(5) }, '... and a value when there is none';
    is-deeply \(42).raku, do { my \x = 42; \(x).raku }, 'a term for a value captures the value';
}

{
    my @a = 1, 2;
    is @a.first(-> *@r { @r[0] = 7 }), 1, '.first calls a slurpy callback with a list';
    is-deeply @a, [1, 2], '... that is not the array';
    my @b = [1, 2], [3, 4];
    is @b.first(-> *@r { @r[0].elems == 2 && @r.elems == 1 }).join, '12', '... of the one element';
    is @a.first(-> |c { c[0] == 2 }), 2, '.first calls a callback with a capture';
}
