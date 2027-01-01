use Test;

# Small closures that compute with their argument, a captured scalar and
# scalars of their own.

plan 32;

{
    my $k = 10;
    my &f = { $_ + $k };
    is f(1), 11, 'a block adds a captured scalar';
    is f(1.5), 11.5, 'with a Rat';
    is f('3'), 13, 'with a Str';
    is (1, 2, 3).map({ $_ + $k }).List, (11, 12, 13), 'in .map';
    my @a = 1, 2, 3;
    is @a.map({ $_ * $k }).eager, [10, 20, 30], 'in .map of an array';
    is @a.grep({ $_ * $k > 10 }).List, (2, 3), 'in .grep';
    my $n = 0;
    for @a.map({ $_ + $k }) { $n += $_ }
    is $n, 36, 'in a .map read one at a time';
}

{
    my $k = 1;
    my &f = -> $x { $x + $k };
    is f(1), 2, 'before the variable changes';
    $k = 5;
    is f(1), 6, 'after the variable changes';
    $k = 'a';
    dies-ok { f(1) }, 'a captured value that is no number';
    $k = 2;
    is f(1), 3, 'and a number again';
}

{
    my @f = (1, 2, 3).map(-> $k { -> $x { $x * $k } });
    is @f.map({ $_(10) }).List, (10, 20, 30), 'each closure has its own variable';
}

{
    my $k = 1;
    my &f = { $_ + $k };
    sub other($k) { f(1) }
    is other(100), 2, 'a variable of the caller with the same name is not seen';
    is other(100), 2, 'nor in a second call';
}

{
    sub deep($n) {
        my $q = $n;
        my &f = { $_ + $q };
        $n ?? f(1) + deep($n - 1) !! f(0)
    }
    is deep(5), 20, 'each level of a recursion has its own variable';
    is deep(5), 20, 'also in a second run';
}

{
    my $k = 1;
    my &f = { $_ + $k };
    my $sum = 0;
    $sum += f(0.5) for ^50;
    is $sum, 75, 'many calls with Rats';
    is f(1), 2, 'then an Int';
}

{
    my $big = 2 ** 62;
    my &f = { $_ + $big };
    is f($big), 2 ** 63, 'a sum that outgrows a machine integer';
    my &g = { $_ > $big };
    is-deeply g(1), False, 'a comparison answers a Bool';
}

# Scalars the block declares.
{
    my @a = 1 .. 20;
    is @a.map({ my $y = $_; $y }).List, (1 .. 20).List, 'a copy of the topic';
    is @a.map({ my $y = $_ + 1; $y * 2 }).sum, 460, 'a value computed in two steps';
    is @a.map(-> $x { my $y = $x; $y++; $y += 2; $y }).sum, 270, 'a variable changed in place';
    is @a, [1 .. 20], 'the array is as it was';
    is (1, 5).map({ my $y = $_; if $y > 2 { my $y = 9; $y } else { $y } }).List, (1, 9),
        'a variable of an inner block';
    is (1, 2.5, 'x', Nil).map({ my $y = $_; $y }).raku, (1, 2.5, 'x', Any).Seq.raku,
        'values of any kind';
}
{
    my @a = 1, 2;
    my $r = @a.map({ my $y = $_; $y }).List;
    $r[0] = 77;
    is $r[0], 77, 'what the block answers is a container';
    is $r[1], 2, 'one for each call';
    is @a, [1, 2], 'and not the element';
    my &f = { my $y = $_; $y };
    is f(1).VAR.name, '$y', 'with the name of the variable';
}
{
    my $y = 100;
    my $k = 3;
    my &f = { my $y = $k; $k = $_; $y };
    is f(7), 3, 'the old value of a captured variable';
    is "$k $y", '7 100', 'which is stored, and a variable of the same name outside is not';
}
