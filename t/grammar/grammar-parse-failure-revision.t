# A failed full `.parse` of a 6.c/6.d grammar returns Nil. That path skips the
# diagnostic re-match a 6.e grammar's Failure needs, since its Failure is never
# seen (#22602).
use Test;

grammar Old {
    token TOP { <word>+ % ' ' }
    token word { :i :m [ 'abc' | 'def' ] }
}

ok Old.parse('abc def'), 'a matching input parses';
nok Old.parse('abc xyz').defined, 'a failed parse is undefined';
is Old.parse('abc xyz').raku, 'Nil', 'a 6.c/6.d grammar returns Nil';
is Old.subparse('abc xyz').to, 3, 'subparse still reports how far it got';
for ^50 {
    Old.parse('xyz') and flunk 'repeated failed parses stay failed';
}
pass 'repeated failed parses';

done-testing;
