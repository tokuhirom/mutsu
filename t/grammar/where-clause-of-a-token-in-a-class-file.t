use v6;
use lib 't/lib';
use Test;
use TokenWithAWhereClause;

# #25975: the `where` clause of a token's parameter read a variable of the
# package instead of the parameter.

plan 6;

my &word = TokenWithAWhereClause.tokenize;
ok  'say foo' ~~ / <&word: 'foo'> /, 'the clause reads the parameter';
nok 'say foo' ~~ / <&word: 'bar'> /, 'and the body too';
throws-like { 'say foo' ~~ / <&word: ''> / }, X::TypeCheck::Binding::Parameter,
    'a value that the clause refuses';

my &between = TokenWithAWhereClause.between;
ok  'x' ~~ / <&between('a', 'b')> /, 'a clause on a later parameter';
nok 'x' ~~ / <&between('c', 'b')> /, 'the first parameter in the body';
throws-like { 'x' ~~ / <&between('c', 'B')> / }, X::TypeCheck::Binding::Parameter,
    'the later parameter is refused';
