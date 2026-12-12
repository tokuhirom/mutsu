use Test;

# In a grammar `rule`, whitespace before a `$`/`$$` anchor is significant like
# whitespace after any atom: it becomes `<.ws>`, so `rule TOP { ... $ }`
# consumes a trailing newline (#21483, Parse::Selenese).

plan 8;

grammar H { rule TOP { ^ 'end' $ } }
ok H.parse("end\n"), 'rule TOP { ^ ... $ } accepts a trailing newline';
ok H.parse("end"), 'and no trailing whitespace';

grammar I { rule TOP { 'end' $ } }
ok I.subparse("end  "), 'trailing spaces before $';

grammar N { rule TOP { ^ 'end'$ } }
nok N.parse("end\n"), 'no whitespace before $, no <.ws>';

grammar L { rule TOP { a b $$ } }
nok L.subparse("a b\n"), 'the <.ws> before $$ eats the newline, as in rakudo';

grammar V { rule TOP { $<k>=\w+ $<v>=\w+ } }
is ~V.parse("x y")<v>, 'y', 'whitespace before a $<name> capture is still significant';

grammar W { rule TOP { (\w+) $0 } }
ok W.parse("ab ab"), 'whitespace before a $0 backreference is still significant';

grammar D {
    rule TOP { ^ '<a>' <items> '</a>' $ }
    rule items { <item>* }
    rule item { '<' 'z' '>' }
}
ok D.parse("<a>\n<z>\n<z>\n\n</a>\n"), 'a document grammar ending in a newline';
