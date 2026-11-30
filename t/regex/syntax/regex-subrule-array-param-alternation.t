use Test;

plan 12;

grammar LexicalArray {
    token TOP { :my @words = <foo bar>; <one(@words)> }
    token one(@words) { @words }
}
ok LexicalArray.parse('bar'), 'a rule parameter uses a lexical array as alternation';
nok LexicalArray.parse('baz'), 'the array alternation rejects absent words';

grammar LiteralArray {
    token TOP { <one(<foo bar>)> }
    token one(@words) { @words }
}
ok LiteralArray.parse('bar'), 'a literal array argument binds to the rule parameter';
nok LiteralArray.parse('baz'), 'the literal array keeps its alternatives';

my @outer = <foo bar>;
grammar OuterArray {
    token TOP { <one(@outer)> }
    token one(@words) { @words }
}
ok OuterArray.parse('bar'), 'an outer array argument binds to the rule parameter';
nok OuterArray.parse('baz'), 'the outer array does not match another word';
@outer = <baz qux>;
nok OuterArray.parse('bar'), 'a later call does not reuse the earlier alternatives';
ok OuterArray.parse('baz'), 'a later call reads the changed array';

grammar NamedArray {
    token TOP { <one(:words(<foo bar>))> }
    token one(:@words) { @words }
}
ok NamedArray.parse('bar'), 'a named array parameter also reads the array argument';

grammar ArrayWithCode {
    token TOP { <one(<foo bar>)> }
    token one(@words) { @words { make @words.join(',') } }
}
is ArrayWithCode.parse('bar')<one>.made, 'foo,bar',
    'a code block sees the same array as the regex interpolation';

grammar ScalarArray {
    token TOP { <one(<foo bar>)> }
    token one($words) { $words }
}
nok ScalarArray.parse('bar'), 'a scalar parameter still itemizes the array';
ok ScalarArray.parse('foo bar'), 'scalar interpolation keeps its string context';
