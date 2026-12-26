use Test;

# https://github.com/tokuhirom/mutsu/issues/24037
# A bracketed list of codepoints in a character class is one run, an
# alternative beside the single characters.

plan 15;

is ~('AB' ~~ /<[\x[41,42]]>/), 'AB', 'the run matches as a whole';
nok 'A' ~~ /<[\x[41,42]]>/, 'its first character alone does not';
is ~('xAB' ~~ /<[\c[LATIN CAPITAL LETTER A, LATIN CAPITAL LETTER B]]>/), 'AB', 'a list of names';
is ~('AB' ~~ /<[\o[101,102]]>/), 'AB', 'a list of octal numbers';
is ~('xabcab' ~~ /<[\x[61,62]c]>+/), 'abcab', 'beside a single character';
is ~('xcab' ~~ /<[c \x[61,62]]>+/), 'cab', 'written after it';
is ~('ab12' ~~ /<[\x[61,62]] + [0..9]>+/), 'ab12', 'in a part of a union';
is ~('ab12' ~~ /<[\x[61,62]] + digit>+/), 'ab12', 'united with a named class';
is ~('abxyz' ~~ /<-[\x[61,62]]>/), 'b', 'a negated class does not start at the run';
is ~('ab-acd' ~~ /<-[\x[61,62] b]>/), '-', 'nor at one of its characters';
is ~("e\x[301]" ~~ /^<[\x[65,301]]>$/), "\x[E9]", 'a list that is one grapheme is one character';
is ~('zz' ~~ /<[\x[7A]]>/), 'z', 'one number is one character';
grammar G { token TOP { <[\x[61,62] c]>+ } }
is ~G.parse('abc'), 'abc', 'in a grammar';
is 'abcab'.comb(/<[\x[61,62]]>/).join('|'), 'ab|ab', '.comb';
is 'xaby'.subst(/<[\x[61,62]]>/, '-'), 'x-y', '.subst';
