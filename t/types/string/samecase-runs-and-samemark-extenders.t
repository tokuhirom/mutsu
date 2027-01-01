use Test;

# `samecase` converts neighbours of one case as one string; `samemark` puts
# what follows the first codepoint of the source's characters on the first
# codepoint of the target's.

plan 21;

is 'ΟΔΟΣ'.samecase('Aa'), 'Οδος', 'a sigma that ends a word gets its final form';
is 'ΑΣ ΣΑΣ'.samecase('Aa'), 'Ασ σας', '... judged by the characters converted with it';
is 'ΑΣΣ ΑΣ'.samecase('aAa'), 'αΣσ ας', '... also after the pattern has ended';
{
    my $text = 'Abcd';
    $text ~~ s:ii/\w+/ΟΔΟΣ/;
    is $text, 'Οδος', ':ii of a substitution does the same';
}
is 'ab'.samecase("q\x[307]Q\x[307]"), 'aB', 'a character of several codepoints counts once';
is 'abc'.samecase('Ⅷa'), 'abc', 'a numeral is no upper case letter';
is 'abc'.samecase('ⒶA'), 'aBC', '... nor is a circled one';
is "i\x[307]x".samecase('Aa'), "\x[130]x", 'the result is composed';
is 'abcdef'.samecase('A b'), 'Abcdef', 'a space keeps the character as it is';
is 'ßß'.samecase('Aa'), 'SSß', 'a letter that grows counts once';
is 'abc'.samecase(''), 'abc', 'an empty pattern changes nothing';

is '가나'.samemark('a'), "\x[1100]\x[1102]", 'a Hangul syllable keeps its first letter';
is "👨\x[200D]👩".samemark('é'), "👨\x[301]", 'an emoji sequence keeps its first person';
is 'ab'.samemark("\x[915]\x[94D]\x[937]"), "a\x[94D]\x[937]b\x[94D]\x[937]",
    'all that follows the first codepoint is a mark';
is 'éàü'.samemark('a'), 'eau', 'marks go away';
is 'abc'.samemark('éa'), 'ábc', 'the last character counts for the rest';
is "a\x[323]\x[307]".samemark("e\x[301]"), 'á', 'marks are replaced';
is "\x[301]a".samemark('ê'), "\x[301,302]â", 'a lone mark is the first codepoint';
is 'ﬁ'.samemark('é'), "ﬁ\x[301]", 'a ligature stays one';
is 'abc'.samemark(''), 'abc', 'an empty source changes nothing';
is ''.samemark('é'), '', 'an empty target stays empty';
