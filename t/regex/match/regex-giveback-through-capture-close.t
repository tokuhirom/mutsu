use Test;

# A greedy run gives back characters until what follows it matches. When a
# capture group or an alias closes right after the run (`(\w+) '='`,
# `$<k>=[a+] 'ab'`), the atom after the close is still the one tested at the
# given-back position, and the captures must be the ones of the end that
# matched. Expected values are rakudo's.

plan 16;

ok "aab" ~~ / (a+) 'ab' /, 'a group gives back into the literal after it';
is ~$0, 'a', '... and captures the shorter run';

ok "aab" ~~ / $<k>=[a+] 'ab' /, 'an alias gives back the same way';
is ~$<k>, 'a', '... and captures the shorter run';

ok "aaab" ~~ / ((a+)) 'ab' /, 'nested groups close one after another';
is ~$0[0], 'aa', '... and the inner one captures the shorter run';

ok "key3=value-3; n=123" ~~ / (\w+) '=' (\d+) /, 'a scan past a failing word';
is ~$0, 'n', '... finds the word before the digits';
is ~$1, '123', '... and the digits';

nok "abc def ghi" ~~ / (\w+) '=' (\w+) '=' /, 'no give-back position can match';

ok "x=y=z=" ~~ / ( \w+ ) '=' ( \w+ ) '=' ( \w+ ) '=' /, 'three groups in a row';
is $/.list.map(~*).join(','), 'x,y,z', '... capture each word';

ok "aé=b" ~~ / (\w+) '=' /, 'a non-ASCII run';
is ~$0, 'aé', '... is captured whole';

ok "abab" ~~ / (<[ab]>+) 'b' $ /, 'the run gives back the one character the tail needs';
is ~$0, 'aba', '... and keeps the rest';
