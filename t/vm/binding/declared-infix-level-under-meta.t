use Test;

# The `R` and the hyper form of an operator declared `is tighter` or `is looser`
# keep its level (#25830). What rakudo 2026.11 answers.

plan 60;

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
{
    # `R` turns the side of `is assoc<right>`; the plain form keeps it.
    sub infix:<op>($a, $b) is looser(&infix:<*>) is assoc<right> { "($a $b)" }
    is (1 Rop 3 op 4), '((3 4) 1)', 'a right-associative operator after its R form';
    is (1 op 2 Rop 3), '(3 (1 2))', '... before it';
    is (1 Rop 2 Rop 3), '(3 (2 1))', '... twice under R';
    is (1 op 2 op 3), '(1 (2 3))', '... without R';
    is (1 RRop 2 RRop 3), '(1 (2 3))', '... under two R';
    is (1 »op« 2 »op« 3), '(1 (2 3))', '... under a hyper';
}
{
    sub infix:<op>(*@a) is tighter(&infix:<+>) is assoc<chain> { "(@a[])" }
    is (1 Rop 2 Rop 3), '(3 (2 1))', 'an operator that is assoc<chain>, twice under R';
    is (1 op 2 Rop 3), '(3 (1 2))', '... after its plain form';
    is (1 op 2 op 3), '(2 3)', '... and the value of a plain chain is that of its last pair';
}
{
    sub infix:<op>($a, $b) is assoc<chain> { $a < $b ?? $b !! 0 }
    is (1 op 5 op 3 op 9), 0, 'a chain ends at the first pair that is false';
    is (1 op 2 op 3), 3, '... or with the last one';
}
{
    sub infix:<mul>($a, $b) is looser(&infix:<||>) is assoc<left> { "($a $b)" }
    is (1 mul 2 RRmul 3 - 4), '((1 2) -1)', 'two R leave the side of an operator';
    is (1 mul 2 Rmul 3), '(1 (3 2))', '... one R turns it';
}
{
    is 10 - 2 RR- 3, 5, 'two R over a built-in operator';
    is 10 RR- 2 RR- 3, 5, '... twice';
    is 2 RR** 3 RR** 2, 512, '... over **';
}
{
    use MONKEY-SEE-NO-EVAL;
    sub infix:<op>(*@a) is tighter(&infix:<+>) is assoc<list> { "(@a[])" }
    is (1 op 2 op 3), '(1 2 3)', 'an operator that is assoc<list>';
    nok (try EVAL '1 op 2 Rop 3'), '... does not mix with its R form';
}
# An operand that starts with a prefix operator, beside an operator that binds
# tighter than the prefix does.
{
    sub infix:<zz>($a, $b) is tighter(&infix:<**>) { "($a zz $b)" }
    my $v = 4;
    is 1 zz -2, '(1 zz -2)', 'a prefix operator after an operator tighter than **';
    is 1 Rzz -2, '(-2 zz 1)', '... after its R form';
    is 1 RRzz -2, '(1 zz -2)', '... after its RR form';
    is 1 «zz« -2, '(1 zz -2)', '... after a hyper form';
    is 1 Rzz !2, '(False zz 1)', '... a !';
    is 1 Rzz ++$v, '(5 zz 1)', '... a ++';
    is 1 zz -2 ** 2, '(1 zz -4)', 'the prefix takes a ** after it';
    is 1 zz ~2 zz 3, '(1 zz (2 zz 3))', '... and the operator itself';
}
{
    sub infix:<zz>($a, $b) is equiv(&infix:<**>) { "($a zz $b)" }
    is 1 zz -2, '(1 zz -2)', 'after an operator at the level of **';
    is 1 Rzz -2, '(-2 zz 1)', '... and its R form';
    is 1 zz -2 ** 2, '(1 zz -4)', '... with a ** in the operand';
}
{
    sub infix:<zz>(\a, \b) is equiv(&infix:<**>) { "(" ~ a ~ "z" ~ b ~ ")" }
    is (1 RRzz 2 RRzz 3), '((1z2)z3)', 'an operator at the level of ** groups to the left under RR';
    is (1 RRzz 2 zz 3), '((1z2)z3)', '... before the plain one';
    is (1 Rzz 2 Rzz 3), '((3z2)z1)', '... and to the right under R';
}
