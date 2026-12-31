use Test;

# The `R` and the hyper form of an operator declared `is tighter` or `is looser`
# keep its level (#25830). What rakudo 2026.11 answers.

plan 28;

{
    sub infix:<op>($a, $b) is tighter(&infix:<+>) { $a * 10 + $b }
    is 1 + 1 Rop 2 + 1, 23, 'tighter than +';
    is 1 + 1 R[op] 2 + 1, 23, '... as R[op]';
    is 1 + 1 [Rop] 2 + 1, 23, '... as [Rop]';
    is 2 * 1 Rop 2 * 3, 62, '... and looser than *';
    is 1 Rop 2 Rop 3, 321, 'a chain groups to the right';
    is 1 op 2 Rop 3, 42, '... and takes the nearest operand';
    is 1 Rop 2 op 3, 213, 'the plain form after it groups to the left';
    is 1 Rop 2 Rop 3 op 4, 3241, '... within the last application';
    is 1 + 1 Rop 2 + 3 Rop 4, 65, 'two in a sum';
    is (1 + (1, 2) »op» 2 + 1), 4, 'the hyper form';
    is ((1, 2) »Rop» 3).join(','), '31,32', '... of the reversed one';
    is (1, 2 Zop 3, 4).join(','), '13,24', 'Z is a list infix still';
    is ([Rop] 1, 2, 3), 321, 'the reduction';
}
{
    sub infix:<op>($a, $b) is looser(&infix:<+>) { $a * 10 + $b }
    is 1 + 1 Rop 2 + 1, 32, 'looser than +';
    is 1 Rop 2 Rop 3, 321, '... in a chain';
}
{
    sub infix:<op>($a, $b) is tighter(&infix:<*>) { $a ~ $b }
    is 2 * 1 Rop 2 * 3, 126, 'tighter than *';
}
{
    sub infix:<op>($a, $b) is tighter(&infix:<==>) { $a ~ $b }
    is-deeply 21 == 1 Rop 2, True, 'tighter than ==';
}
{
    sub infix:<op>($a, $b) is looser(&infix:<==>) { "$a$b" }
    is (21 == 21 Rop 2 == 3), 'FalseTrue', 'looser than ==';
}
{
    sub infix:<op>($a, $b) is looser(&infix:<||>) { "$a$b" }
    is (0 || 4 Rop 2 || 3), '24', 'looser than ||';
}
{
    sub infix:<op>($a, $b) is tighter(&infix:<||>) { "$a$b" }
    is (0 || 4 Rop 2 || 3), '24', 'tighter than ||';
}
{
    sub infix:<op>($a, $b) is tighter(&infix:<+>) { $a * 10 + $b }
    sub infix:<oq>($a, $b) is tighter(&infix:<op>) { $a ~ $b }
    is 1 Rop 2 Roq 3 Rop 4, 721, 'two levels between the same two built-in ones';
}
{
    sub infix:<op>($a, $b) is tighter(&infix:<+>) { $a * 10 + $b }
    sub infix:<oq>($a, $b) is equiv(&infix:<op>) { $a ~ $b }
    is 1 Rop 2 Roq 3 op 4, 3241, 'two operators of one level';
}
{
    sub infix:<op>(*@a) is tighter(&infix:<+>) is assoc<list> { @a.join: ',' }
    is 'a' ~ 1 Rop 2 Rop 3, 'a3,2,1', 'a list-associative operator';
}
{
    throws-like 'sub infix:<op>($a, $b) is tighter(&infix:<+>) is assoc<non> { }; 1 Rop 2 Rop 3',
        X::Syntax::NonAssociative, 'a non-associative operator';
}
{
    sub infix:<op>($a, $b) is tighter(&infix:<**>) { $a ~ $b }
    is 2 ** 1 Rop 2, 2097152, 'tighter than **';
    is 0 op 1 Rop 2, '021', '... after the plain form';
    is -1 Rop 2, -21, '... and than a prefix';
}
{
    sub infix:<op>($a, $b) is looser(&infix:<**>) { $a ~ $b }
    is 2 * 2 Rop 3 ** 2, 184, 'looser than ** and tighter than *';
}
