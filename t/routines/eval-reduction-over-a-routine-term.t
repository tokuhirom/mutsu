use Test;

# The routine of a reduction can be a term: `[[&($f)]] 1, 2, 3` was a syntax
# error (#24063). This file passes under both mutsu and raku.

plan 21;

my $plus = &infix:<+>;
my $minus = &infix:<->;
my $join = -> $a, $b { "($a $b)" };

is ([[&($plus)]] 1, 2, 3), 6, 'a routine in a variable';
is ([[&($join)]] 1, 2, 3), '((1 2) 3)', 'a block';
is ([[&($plus)]](1, 2, 3)), 6, 'with parentheses';
is ([[&($minus)]] 7), 7, 'one value';
my @list = 4, 5, 6;
is ([[&($plus)]] @list), 15, 'an array';
is-deeply ([\[&($plus)]] 1, 2, 3).List, (1, 3, 6), 'the triangle form';
is ([R[&($minus)]] 1, 2, 10), 7, 'under R';
is ([[&($plus)]] 1, 2, k => 3), 3, 'a named argument is left out';
is ([[&($plus)]] ([[&($plus)]] 1, 2), 3), 6, 'one in another';
is ((1, 2) >>[&($plus)]<< (3, 4)), (4, 6), 'a hyper operator over a term';

my &item = $(&infix:<+>);
is ([[&item]] 1, 2, 3), 6, 'a &-variable that was given an item';
is ((1, 2) >>[&item]<< (3, 4)), (4, 6), '... under a hyper operator';

for '[[&f]] 1, 2, 3', '[\[&f]] 1, 2, 3', '[R[&f]] 1, 2, 3', '[[&($plus)]] 1, 2, 3' -> $code {
    my $infix = $code.AST.statements[0].expression.infix;
    $infix = $infix.infix if $infix ~~ RakuAST::MetaInfix;
    isa-ok $infix, RakuAST::FunctionInfix, "the infix of $code";
}
my &f = $minus;
is '[R[&f]] 1, 2, 10'.AST.EVAL, 7, 'a named routine from its AST';
is '[R[&($minus)]] 1, 2, 10'.AST.EVAL, 7, 'a term from its AST';

is &(1; 2), 2, '&(...) of two statements is the last one';
is '&(1; 2)'.AST.EVAL, 2, '... from its AST';
is-deeply &(1, 2), $(1, 2), '&(...) is an item';
