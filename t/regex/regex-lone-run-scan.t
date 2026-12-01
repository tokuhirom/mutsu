use Test;

# A scan for a pattern that is one greedy run (`\d+`, `<[a..z]>+`, `\w ** 2..*`)
# finds each match as the run's full length. Its answers must be the
# engine's: grapheme clusters, non-ASCII characters and a minimum count
# included. Expected values are rakudo's.

plan 11;

my $text = "ab12 cd345\te6 7-8 éa x\x[301]y 99";

is $text.comb(/ \d+ /).join('|'), '12|345|6|7|8|99', 'comb of a digit run';
is $text.comb(/ <[a..z]>+ /).join('|'), 'ab|cd|e|a|y', 'comb of a class run (x with a mark is not in the class)';
is $text.comb(/ \w+ /).join('|'), "ab12|cd345|e6|7|8|éa|x\x[301]y|99", 'a word run keeps clusters whole';
is $text.comb(/ \s+ /).elems, 6, 'whitespace runs';
is $text.comb(/ \d ** 2..* /).join('|'), '12|345|99', 'a run with a minimum of two';
is ($text ~~ m:g/ \d+ /).map(~*).join('|'), '12|345|6|7|8|99', 'm:g of a digit run';
is ($text ~~ m:g/ \d+ /).map(*.from).join(','), '2,7,12,14,16,24', '... at the right positions';
is "aaa".comb(/ a+ /).join('|'), 'aaa', 'a whole-subject run';
is "".comb(/ a+ /).elems, 0, 'an empty subject';
is "1\r\n2".comb(/ \N+ /).join('|'), '1|2', 'a run stops at a CRLF cluster';
is "x\x[301]\x[302]9".comb(/ \d+ /).join('|'), '9', 'a combining mark is not a digit';
