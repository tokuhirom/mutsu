use Test;

plan 21;

# An operator declared `is assoc<list>` takes a whole chain in one call, also
# under `R`, `Z` and `X` (#25612).

{
    my sub infix:<lst>(*@a) is assoc<list> { '(' ~ @a.join(' ') ~ ')' }
    is (1 lst 2 lst 3), '(1 2 3)', 'a chain is one call';
    is (1 Rlst 2 Rlst 3), '(3 2 1)', '... under R too';
    is (1 Rlst 2), '(2 1)', '... of two operands';
    is ((1 Rlst 2) Rlst 3), '(3 (2 1))', 'parentheses keep a call apart';
    is (1 Rlst (2 Rlst 3)), '((3 2) 1)', '... on the right side';
    is ((1, 2) Zlst (3, 4) Zlst (5, 6)).join(','), '(1 3 5),(2 4 6)', 'Z';
    is ((1, 2) RZlst (3, 4) RZlst (5, 6)).join(','), '(5 3 1),(6 4 2)', 'RZ';
    is ((1, 2) Xlst 3 Xlst (4, 5)).join(','), '(1 3 4),(1 3 5),(2 3 4),(2 3 5)', 'X';
    is ([Zlst] (1, 2), (3, 4), (5, 6)).join(','), '(1 3 5),(2 4 6)', '[Z]';
    is ((1..*) Zlst (1..*) Zlst (1..*)).head(2).join(','), '(1 1 1),(2 2 2)', 'Z of endless lists';
    is zip((1, 2), (3, 4), (5, 6), :with(&infix:<lst>)).join(','), '(1 3 5),(2 4 6)', 'zip(:with)';
    is cross((1, 2), (3,), (5,), :with(&infix:<lst>)).join(','), '(1 3 5),(2 3 5)', 'cross(:with)';
    my $n = 0;
    is ($n++ Rlst $n++ Rlst $n++), '(2 1 0)', 'the operands are computed from the left';
}
{
    my sub infix:<rr>($a, $b) is assoc<right> { "($a $b)" }
    is (1 rr 2 rr 3), '(1 (2 3))', 'a right-associative operator';
    is (1 Rrr 2 Rrr 3), '(3 (2 1))', '... under R';
    is ((1, 2) Zrr (3, 4) Zrr (5, 6)).join(','), '(1 (3 5)),(2 (4 6))', '... under Z';
}
{
    my sub infix:<ll>($a, $b) { "($a $b)" }
    is (1 Rll 2 Rll 3), '((3 2) 1)', 'an operator without a trait under R';
    is ((1 Rll 2) Rll 3), '(3 (2 1))', '... with parentheses';
}

throws-like 'sub infix:<lst>(*@a) is assoc<list> { }; 1 lst 2 Rlst 3', X::Syntax::NonListAssociative,
    'an operator does not chain with its reversed form';
throws-like 'sub infix:<lst>(*@a) is assoc<list> { }; 1 Rlst 2 lst 3', X::Syntax::NonListAssociative,
    '... in either order';
throws-like 'sub infix:<lst>(*@a) is assoc<list> { }; 1 + 2 Rlst 3', X::Syntax::NonListAssociative,
    '... nor with another operator of its level';
