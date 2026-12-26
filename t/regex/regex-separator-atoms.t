use Test;

# The separator of `%` and `%%` is one regex atom of any kind, in a `rule` too,
# where the whitespace around it is significant.

plan 26;

grammar Aliased {
    rule  TOP   { <expr> }
    rule  expr  { <term>+ % $<op>=(<[+-]>) }
    token term  { \d+ | '(' ~ ')' <expr> }
}

{
    my $m = Aliased.parse('1+(2-3)+4');
    ok $m, 'a rule with an aliased separator matches';
    is $m<expr><op>.join, '++', 'the alias holds each separator';
    is $m<expr><term>[1]<expr><op>.join, '-', 'and in a nested call';
}

sub matches($name, $rule, $text, %captures?) {
    my $match = $text ~~ /^ <r=$rule> $/;
    is ($match<r> // '').Str, $text, "$name: matches";
    is ($match<r>{.key} // ()).join('|'), .value, "$name: \$<{.key}>" for %captures;
}

matches 'group alias',     my rule { \d+ % $<op>=['+' | '-'] },   '1+2-3', { op => '+|-' };
matches 'quoted alias',    my rule { \d+ % $<op>='+' },           '1+2',   { op => '+' };
matches 'spaced alias',    my rule { \d+ % $<op> = '+' },         '1+2',   { op => '+' };
matches 'class alias',     my rule { \d+ % $<op>=<[+-]> },        '1+2',   { op => '+' };
matches 'escape alias',    my rule { \d+ % $<op>=\W },            '1+2',   { op => '+' };
matches 'array alias',     my rule { \d+ % @<op>=(\W) },          '1+2',   { op => '+' };
matches 'blank before',    my rule { [\d ]+ % $<op>=(\S) },       '1 +2',  { op => '+' };
matches 'code point',      my rule { \d+ % \x[2C] ';' },          '1,2 ;';
matches 'quoted bracket',  my rule { \d+ % [ ']' | ',' ] ';' },   '1]2 ;';

matches 'token: code point',    my token { \d+ % \x[2C] },        '1,2';
matches 'token: bare hex',      my token { \d+ % \x2C },          '1,2';
matches 'token: named',         my token { \d+ % \c[COMMA] },     '1,2';
matches 'token: ) in quotes',   my token { \d+ % ( ')' ) },       '1)2';
matches 'token: ] in quotes',   my token { \d+ % [ ']' | ',' ] }, '1]2,3';
matches 'token: ] in a class',  my token { \d+ % <[\]+]> },       '1+2]3';
matches 'token: %%',            my token { \d+ %% \x[2C] },       '1,2,';
