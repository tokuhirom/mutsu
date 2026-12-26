use Test;

plan 14;

# A block that takes more than one of its arguments apart.

{
    my &c = -> ($a, $b), ($d, $e) { "$a$b$d$e" };
    for ^2 {
        is c((1, 2), (3, 4)), '1234', 'two lists';
        is c([5, 6], (7, 8)), '5678', 'an Array and a List';
        dies-ok { c((1, 2), (3, 4, 5)) }, 'a part too many';
        dies-ok { c((1, 2), 3) }, 'no list';
    }
}

{
    my &c = -> $x, [$a, $b], $y, ($d) { "$x$a$b$y$d" };
    for ^2 { is c(1, (2, 3), 4, (5,)), '12345', 'among plain parameters' }
    my &g = -> ($a, $b), ($d, $e) { -> { $a + $e } };
    my @k = g((1, 2), (3, 4)), g((5, 6), (7, 8));
    is @k[0](), 5, 'an inner closure keeps its parts';
    is @k[1](), 13, 'of its own call';
}

{
    my &c = -> [$a, $b], $x, [$d, $e] { "$a$b$x$d$e" };
    for ^2 { is c([1, 2], 3, [4, 5]), '12345', 'square brackets on both sides' }
}
