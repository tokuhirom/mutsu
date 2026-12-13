use Test;

# The compiled engine shares the ASCII acceptance set of a literal atom
# between every regex of a thread (issue #17640). The set must still be
# keyed by :ignorecase, and a grapheme that merely starts with the literal
# must still fail it.

plan 8;

ok  'a' ~~ /a/,        'plain literal matches itself';
nok 'A' ~~ /a/,        'plain literal does not match the other case';
ok  'A' ~~ /:i a/,     ':i literal matches the other case after a plain one';
nok 'A' ~~ /a/,        'plain literal still case-sensitive after an :i one';

ok  'xyz' ~~ /:i XYZ/, ':i sequence of shared literals';
is  ('aAbB' ~~ m:g/b/).elems, 1, 'global match counts only the exact case';

nok "a\x[301]" ~~ /^a$/, 'literal does not match a synthetic grapheme base';
nok "a\x[301]" ~~ /^a/, 'nor as a prefix';
