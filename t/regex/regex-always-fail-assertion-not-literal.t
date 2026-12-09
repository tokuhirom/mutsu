use Test;

# `<!>` never matches -- not even a `!` in the subject. It used to fall into
# the "unknown name matches as literal text" fallback and match `!`, which
# broke Alma's `1 != 2` (its `postfix` method ends in `/<!>/(self)`).

plan 8;

nok '!' ~~ /<!>/, '<!> does not match a !';
nok 'a!b' ~~ /<!>/, '<!> does not match anywhere in a string with a !';
nok '!' ~~ token { <!> }, 'nor in a token';

my @empty;
nok '!' ~~ /@empty/, 'an empty array alternation does not match a !';

grammar G {
    rule TOP { <termish> +% <infix> }
    rule termish { <term> <postfix> * }
    token term { \d+ }
    token infix { '!=' }
    token postfix { <!> }
}
ok G.parse('1 != 2'), 'a <!> token never eats the ! of a following !=';
is G.parse('1 != 2')<termish>[0]<postfix>.elems, 0, 'and leaves no postfix capture';

grammar M {
    token TOP { \d <postfix>* .* }
    method postfix { /<!>/(self) }
}
ok M.parse('1 !'), 'a method answering /<!>/(self) matches nothing';
is M.parse('1 !')<postfix>.elems, 0, 'so it adds no capture';
