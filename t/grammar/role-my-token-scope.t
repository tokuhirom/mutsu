use Test;

plan 9;

# #22244: a body-lexical rule (`my token name`) is in scope of the rules of
# its own body only, and a dotted `<.name>` is always a method call.

grammar K { my token wd { \w+ }; token TOP { <.wd> } }
dies-ok { K.parse('hello') }, '<.name> does not call a body-lexical rule';

role RA { my token word { 'lex' }; token a-thing { <word> } }
grammar G does RA { token TOP { <.word> }; token T2 { <word> }; token word { \w+ } }
is ~G.parse('hello'), 'hello', '<.name> calls the method, not a composed role\'s lexical';
is ~G.parse('hello', :rule<T2>), 'hello', 'a composing grammar\'s <name> does not see the role\'s lexical';
is ~G.parse('lex', :rule<a-thing>), 'lex', 'the role\'s own rule calls its lexical';

role A { token comment { '(' ')' } }
role B { my token comment { '[' ']' }; token CF { <.comment> || ' ' }; token own { <comment> } }
grammar GB does A does B { token TOP { <CF> } }
ok GB.parse(' '), 'a role whose lexical shares a method name: first parse';
is ~GB.parse('()'), '()', 'the dotted call keeps reaching the method on a later parse';
is ~GB.parse('[]', :rule<own>), '[]', 'the role\'s plain <name> reaches its lexical';

role R2 {
    my token key { <alpha>+ }
    my token semi { ';' }
    my token times($n) { 'ab' ** {$n} }
    token pair { <key> <?semi> }
    token rep { <times(2)> }
}
grammar G2 does R2 { token TOP { <pair> ';' } }
class Act { method key($/) { make ~$/ ~ '!' }; method pair($/) { make $<key>.made } }
is G2.parse('abc;', :actions(Act))<pair>.made, 'abc!', 'a bound lexical call captures and reduces under its own name';
is ~G2.parse('abab', :rule<rep>), 'abab', 'a bound lexical call takes arguments';
