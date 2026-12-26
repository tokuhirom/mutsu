use Test;

# `:s` switched on inside a group, and blanks next to a word boundary.

plan 16;

grammar InToken {
    token TOP { [ :s a b ] c }
}
is ~InToken.parse("a b c"), "a b c", 'the blank that ends a :s group in a token';
is ~("a b c" ~~ token { (:s a b ) c })[0], "a b ", 'and a :s capture';
is ~("a b c" ~~ token { $<x>=[:s a b ] c })<x>, "a b ", 'and a named :s group';
is ~("a b c" ~~ / [:s a b ] c /), "a b c", 'the same in a plain regex';
nok "a b c" ~~ token { [:s a b] c }, 'no blank before the bracket';
nok "a b c" ~~ token { [ a b ] c }, 'no :s';

is ~("a b c" ~~ / [ :s a | b ]+ /), "a b ", ':s holds in every branch of its group';
is ~("a b c" ~~ / ( :s a | b )+ /), "a b ", 'and of its capture';
is ~("a b c" ~~ / [ :s a || b ]+ /), "a b ", 'and in sequential branches';

is ~("a b" ~~ rule { << a << b }), "a b", 'blank before a left boundary';
is ~("a b" ~~ rule { ^ a << b >> $ }), "a b", 'boundaries around an atom';
nok "a b" ~~ rule { ^ a >> b$ }, 'blank before a right boundary';
is ~("a b" ~~ rule { ^ a>> b$ }), "a b", 'blank after a right boundary';
nok "a b" ~~ rule { ^ a » b$ }, 'the same with »';
is ~("a b" ~~ rule { ^ a» b$ }), "a b", 'blank after »';
is ~("a b" ~~ rule { ^ a « b$ }), "a b", 'blank before «';
