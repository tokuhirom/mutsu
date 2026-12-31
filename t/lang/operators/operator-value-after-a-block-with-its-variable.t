use Test;

# `&infix:<+>` after a block with a `my &infix:<+>` (#25883).

plan 9;

class M { }
{ my &infix:<+> = -> $a, $b { 'variable' }; is &infix:<+>(1, 2), 'variable', 'in the block' }
is &infix:<+>(1, 2), 3, 'after it';
{
    multi infix:<+>(M $, M $) { 7 }
    my $plus = &infix:<+>;
    is $plus(M.new, M.new), 7, 'the candidates in scope';
    is $plus(1, 2), 3, '... beside the built-in ones';
}
{
    my &infix:<+> = -> $a, $b { 'outer' };
    { my &infix:<+> = -> $a, $b { 'inner' } }
    is &infix:<+>(1, 2), 'outer', 'an outer variable';
    my $code = { &infix:<+>(1, 2) };
    is $code(), 'outer', '... in a closure';
}
sub with-parameter(&infix:<+>) { &infix:<+>(1, 2) }
is with-parameter(-> $a, $b { 'parameter' }), 'parameter', 'a parameter';
for -> $a, $b { 'loop' } -> &prefix:<-> { is &prefix:<->.arity, 2, 'a loop variable' }
is &prefix:<->(5), -5, '... after the loop';
