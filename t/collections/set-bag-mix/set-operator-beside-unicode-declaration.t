use Test;

# A declaration of the Unicode spelling of a set operator leaves the ASCII one
# alone, whose operand may be an array variable (#24426).

plan 14;

my @n = 1, 2;
{
    multi sub infix:<∈>(Mu $a, Mu $b) { "mine" }
    is-deeply 1 (elem) @n, True, '(elem) of an array beside a multi ∈';
    is-deeply 5 (elem) @n, False, 'and what is not in it';
    is-deeply 1 (elem) (1, 2), True, '(elem) of a list';
    is-deeply 1 ∈ @n, True, 'the narrower core candidate of ∈ wins';
    is-deeply 1 ∉ @n, False, '∉ is not declared';
}
{
    sub infix:<∈>($a, $b) { "mine" }
    is-deeply 1 (elem) @n, True, '(elem) beside an only ∈';
    is 1 ∈ @n, "mine", 'the only ∈ takes the call';
}
{
    sub infix:<∋>($a, $b) { "mine" }
    is-deeply @n (cont) 1, True, '(cont) beside an only ∋';
    is @n ∋ 1, "mine", 'the only ∋';
}
{
    sub infix:<⊆>($a, $b) { "mine" }
    my @m = 1, 2, 3;
    is-deeply @n (<=) @m, True, '(<=) beside an only ⊆';
    is @n ⊆ @m, "mine", 'the only ⊆';
}
{
    sub infix:<(elem)>($a, $b) { "mine" }
    is 1 (elem) @n, "mine", 'the only (elem)';
    is-deeply 1 ∈ @n, True, '∈ beside it';
    is-deeply 5 ∈ @n, False, 'and what is not in it';
}
