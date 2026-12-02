use Test;

# A scan over a long (>= 256 characters) all-ASCII subject searches its bytes
# for a literal prefix, an inner literal, a leading `$var`'s text and a small
# first-character set. Its answers must be the `[char]` scan's: positions,
# `\r\n` clusters, `:i`, non-ASCII needles and subjects. Expected values are
# rakudo's.

plan 20;

my $pad  = 'abc def ghi ' x 30;                  # 360 ASCII characters
my $long = $pad ~ 'needle QQ x' ~ $pad ~ 'zz9';

is ($long ~~ / 'needle' /).from, 360, 'a literal prefix';
is ($long ~~ / 'QQ' <!after \d> /).from, 367, 'a literal with a look-behind';
nok $long ~~ / 'zzzq-not-here' /, 'an absent literal';
is ($long ~~ / \w+ 'dle' /).from, 360, 'an inner literal';
is ($long ~~ / :i 'NEEDLE' /).from, 360, ':i of a literal (a small first set)';
is ($long ~~ / :i 'ZZ' \d /).from, 731, ':i first set at the tail';
my $n = 'zz9';
is ($long ~~ / $n /).from, 731, 'a leading variable';
my $u = 'zé';
nok $long ~~ / $u /, 'a non-ASCII needle never occurs in an ASCII subject';
nok $long ~~ / 'é' /, 'a non-ASCII literal';
is $long.comb(/ 'abc' /).elems, 60, 'every occurrence of a literal';
is ($long ~~ m:g/ :i 'q' /).map(*.from).join(','), '367,368', 'm:g of a small :i set';

my $crlf = ('x' x 300) ~ "\r\n" ~ 'y';
is ($crlf ~~ / \n /).from, 300, 'a \n matches the whole \r\n cluster';
is ($crlf ~~ / "\r\n" 'y' /).from, 300, 'a literal \r\n';
is ($crlf ~~ / 'x' \n 'y' /).from, 299, 'a \n between two literals';

my $mixed = ('abc ' x 80) ~ 'é needle';
is ($mixed ~~ / 'needle' /).from, 322, 'a non-ASCII subject is searched by characters';
is ($mixed ~~ / :i 'NEEDLE' /).from, 322, '... with a small first set too';

# A first set of five or six bytes (with the `\r` every scan admits) is two
# byte searches whose next hits are kept across one scan's calls.
is ($long ~~ / [ 'zz9' | 'yyq' | 'xxq' | 'wwq' ] /).from, 731, 'a four-way alternation';
is ($long ~~ m:g/ [ 'a' | 'd' | 'g' | 'Q' | 'x' ] /).elems, 184, 'm:g of a five-letter set';
is $long.comb(/ <[adgQx]> \w /).elems, 182, 'comb with a five-letter first set';
nok $long ~~ / [ 'qq' | 'rr' | 'ss' | 'tt' | 'uu' ] /, 'a five-way alternation with no match';
