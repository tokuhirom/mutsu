use Test;

# After a code block, `$/` inside a regex is the match so far, so a quoted
# `"$<name>"` atom reads the capture made earlier in the same match
# (DOM::Tiny's rcdata/raw tokens: `'</' "$<start>" '>'`, #20435). Before any
# code block it is still the regex's own Nil, as in rakudo.

plan 6;

grammar Tag {
    token TOP { :i
        '<' $<start> = <tag> '>'
        { $ = $<start> }
        $<text> = [ .*? ]
        [ | '</' "$<start>" '>' | $ ]
    }
    token tag { :i [ title | textarea ] }
}
is ~Tag.parse('<title>Test</title>')<text>, 'Test', 'closes the tag it opened';
is ~Tag.parse('<textarea>a<b>c</textarea>')<text>, 'a<b>c', 'the lazy body stops at the right close';
is ~Tag.parse('<title>x</textarea>')<text>, 'x</textarea>', 'a different close tag is text';

ok 'aa:aa' ~~ / $<s>=[a+] { } ':' "$<s>" /, 'regex literal after a code block';
nok 'aa:ab' ~~ / ^ $<s>=[a+] { } ':' "$<s>" $ /, 'and it must match the capture';
is ~('abxab' ~~ /(ab)x"$0"/), 'abx', 'without a code block "$0" is still Nil';
