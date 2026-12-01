use Test;

# Short split pieces are stored inline in the Str payload and a regex split
# delivers each piece as it is found (#19685). These pin that the pieces
# themselves are unchanged at the inline boundary (30 bytes), for multi-byte
# text, on a subject large enough that pieces are copied rather than shared,
# and with every adverb that reports separators.

plan 12;

my $p30 = 'a' x 30;
my $p31 = 'b' x 31;
is-deeply "$p30 $p31 c".split(/ \s /).List, ($p30, $p31, 'c'),
    'pieces at and past the inline limit';
is-deeply "x,$p30,y".split(',').List, ('x', $p30, 'y'), 'string splitter at the limit';

is-deeply 'héllo wörld ñ'.split(/ \s+ /).List, ('héllo', 'wörld', 'ñ'),
    'multi-byte pieces';
is 'ééééééééééééééé'.split('x')[0].chars, 15, 'a 30-byte multi-byte piece stays whole';

my $big = ('alpha beta 12345 ' x 8000);
my @pieces = $big.split(/ \s+ /);
is +@pieces, 24001, 'regex split of a large subject: piece count';
is @pieces[0, 1, 2, 23999].join('|'), 'alpha|beta|12345|12345', 'pieces of a large subject';
is @pieces[*-1], '', 'trailing empty piece';

is-deeply 'a1b22c'.split(/ \d+ /, :v).map(*.Str).List, ('a', '1', 'b', '22', 'c'), ':v';
is-deeply 'a1b22c'.split(/ \d+ /, :k).List, ('a', 0, 'b', 0, 'c'), ':k';
is-deeply '1a1'.split(/ \d /, :skip-empty).List, ('a',), ':skip-empty';
is-deeply 'a1b2c'.split(/ \d /, 2).List, ('a', 'b2c'), 'limit';

my $piece = $big.split(/ \s+ /)[1];
$piece ~= '!';
is $piece, 'beta!', 'appending to an inline piece';
