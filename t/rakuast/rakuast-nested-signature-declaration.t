use v6;
use Test;
use experimental :rakuast;

# `.AST` keeps the nested signatures of a declaration, and evaluating the tree
# destructures as the source does (#24314).

plan 9;

sub parameters($source) {
    $source.AST.statements[0].expression.signature.parameters
}

my $array = parameters('my ($a, [$b, $c]) = 1, [2, 3]')[1].sub-signature;
is $array.parameters.elems, 2, '[$b, $c] has its two parameters';
ok $array.is-array, '... and is an array';
nok parameters('my ($a, ($b, $c)) = 1, (2, 3)')[1].sub-signature.is-array, '($b, $c) is not';

my $named = parameters('my ($a, $b [$c, $d]) = 1, [2, 3]')[1];
is $named.target.name, '$b', '$b [$c, $d] keeps its variable';
is $named.sub-signature.parameters.elems, 2, '... and its sub-signature';

is 'my ($a, [$b, *@c]) = 1, [2, 3, 4]; "$a $b @c[]"'.AST.EVAL, '1 2 3 4', 'evaluating [$b, *@c]';
is 'my ($a, $b [$c, $d]) = 1, [2, 3]; "$a $b[] $c $d"'.AST.EVAL, '1 2 3 2 3', 'evaluating $b [$c, $d]';
is 'my ($a, ($b, $c), $d) = 1, (2, 3), 4; "$a $b $c $d"'.AST.EVAL, '1 2 3 4', 'evaluating ($b, $c)';
is 'my ($a, [$b, $c]) := (1, [2, 3]); "$a $b $c"'.AST.EVAL, '1 2 3', 'evaluating a bind';
