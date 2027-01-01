use Test;

# The text in `Match.raku` is written as `Str.raku` writes it, so that the
# result can be read back.

my @texts = 'a$b', 'a@b', 'a{b}', 'a%b&c', "a\x[1]b", "a\x[7F]b", "a\e\b", "a\\b", 'a"b',
    "a\r\n\tb\0", "\x[301]a", "\x[200D]a", "日本a", '$x{ 1 / 0 }a';

plan 2 * @texts + 2;

for @texts -> $text {
    my $match = $text ~~ /a/;
    ok $match.raku.starts-with("Match.new(:orig({$text.raku}), "), "the text of a match in {$text.raku}";
    is $match.raku.EVAL.orig, $text, '... and it reads back';
}

my $match = 'a$b' ~~ / $<name>=[\w] '$' (.) /;
is $match.raku.comb('a\$b').elems, 3, 'the nested matches are written the same way';
is $match.raku.EVAL<name>, 'a', '... and read back';
