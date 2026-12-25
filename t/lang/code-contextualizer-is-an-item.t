use Test;

# `&(...)` is an item contextualizer, and an item that holds code is called as
# the code is (#24018). This file passes under both mutsu and raku.

plan 9;

my $f = * + 1;

for '&($f)', '&(1, 2)' -> $code {
    isa-ok $code.AST.statements[0].expression, RakuAST::Contextualizer::Item, "$code";
}
is '&(1, 2)'.AST.EVAL, (1, 2), '... evaluates to its content';
is '1 R[&(&infix:<->)] 3'.AST.EVAL, 2, 'an operator in a metaoperator';

is &($f)(3), 4, 'a call of &(...)';
is $($f)(3), 4, 'a call of $(...)';
is $(&uc)('a'), 'A', 'a call of an item that holds a routine';
is '&(&uc)("a")'.AST.EVAL, 'A', '... made from its AST';

sub t(|c) { c.raku }
is t((1, 2).map(* + 1)), '\((2, 3).Seq)', '.raku of a capture that holds an unread sequence';
