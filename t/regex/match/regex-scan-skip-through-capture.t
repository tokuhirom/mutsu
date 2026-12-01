use Test;

# An unanchored scan skips the starts inside a failed start's leading run
# (`\w+ …`), and does so when the run sits in a capture group or an alias too.
# Whatever it skips could not have matched; the matches and their captures are
# the ones a start-by-start scan finds. Expected values are rakudo's.

plan 14;

my $line = "key3=value-3; n=123; words=the quick brown fox 3";

ok $line ~~ / (\w+) '=' (\d+) /, 'a group: the first word followed by = and digits';
is "$0 $1", 'n 123', '... captures that word and the digits';

ok $line ~~ / $<k> = [ \w+ ] '=' $<v> = [ <[\w\-]>+ ] /, 'an alias';
is "$<k> $<v>", 'key3 value-3', '... captures the first pair';

nok $line ~~ / ( \w+ ) '=' ( \w+ ) '=' ( \w+ ) '=' /, 'a chain that never matches';

is $line.comb(/ (\w+) '=' /).join('|'), 'key3=|n=|words=', 'comb finds every word before =';

is ($line ~~ m:g/ (\w+) '=' /).map({ ~$_[0] }).join(','), 'key3,n,words',
    'm:g captures every such word';

is "aaab".match(/ (a+) b /).Str, 'aaab', 'the leftmost start wins, not a later one';
is ~$/[0], 'aaa', '... and its group spans the whole run';

ok "xx yy=1" ~~ / (\w+) '=' /, 'a word after a failed word';
is ~$0, 'yy', '... is captured whole';

ok "éé=1" ~~ / (\w+) '=' /, 'a non-ASCII run';
is ~$0, 'éé', '... is captured whole';

is "ab=ab=".comb(/ (\w+) '=' $ /).join('|'), 'ab=', 'a tail anchored at the end';
