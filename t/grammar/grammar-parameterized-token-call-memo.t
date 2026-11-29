use Test;

# A parameterized token called with the same rendered arguments from two
# grammars resolves each grammar's own rule; its candidates are memoized per
# (grammar, rule, arguments) (#12917).

plan 8;

grammar A {
    token TOP { <rep(2)> <rep(3)> }
    token rep($n) { a ** {$n} }
}
grammar B {
    token TOP { <rep(2)> <rep(3)> }
    token rep($n) { b ** {$n} }
}

ok A.parse('aaaaa'), 'A: rep(2) rep(3) over a';
ok B.parse('bbbbb'), 'B: the same calls resolve B.rep';
nok A.parse('bbbbb'), 'A does not match b';
nok B.parse('aaaaa'), 'B does not match a';
ok A.parse('aaaaa'), 'A again, after B filled its entries';

grammar Ind {
    token TOP { <line(0)> }
    token line($i) { ' ' ** {$i} x [ \n <line($i + 1)> ]? }
}
ok Ind.parse("x\n x\n  x"), 'a growing integer argument per nesting level';
nok Ind.parse("x\nx"), 'the argument is what each level matches against';

grammar S {
    token TOP { <w('ab')> }
    token w($s) { $s }
}
ok S.parse('ab'), 'a string argument';
