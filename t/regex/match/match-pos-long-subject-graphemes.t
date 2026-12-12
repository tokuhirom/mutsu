use v6;
use Test;

# Match positions count graphemes. A subject longer than 4 KiB remembers
# whether each of its graphemes is a single code point, and that answer must
# belong to the text it was computed for, not to another long text matched
# next (#21399).

plan 6;

my $plain = 'é' x 3000 ~ 'needle';               # precomposed: one code point each
my $marks = "e\x[301]" x 3000 ~ 'needle';        # e + combining acute: two each

is ($plain ~~ /needle/).from, 3000, 'single-code-point graphemes: .from';
is ($marks ~~ /needle/).from, 3000, 'two-code-point graphemes: .from counts graphemes';
is ($plain ~~ /needle/).from, 3000, 'the first text again after the second';

grammar G { token TOP { <-[n]>* } }
is G.subparse($marks).to, 3000, 'a subparse of the long subject ends at grapheme 3000';
is G.subparse($plain).to, 3000, 'and of the other one too';
is $marks.match(/needle/, :pos(3000)).from, 3000, ':pos counts graphemes in a long subject';
