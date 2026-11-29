use Test;

# `~` appends to a left string it holds alone in place, before the strand
# join; every result, and every operand someone else still holds, must be
# unchanged.

plan 9;

my $a = "x";
my $b = $a ~ "y";
my $c = $b ~ "z";
is ($a, $b, $c).join('|'), 'x|xy|xyz', 'each join is its own string';

my $acc = "";
$acc = $acc ~ $_ for ^5;
is $acc, '01234', 'an accumulation through a variable';

is "" ~ "q", "q", 'empty left';
is "q" ~ "", "q", 'empty right';
is ("n" ~ 1) ~ 2, "n12", 'Int suffixes on a fresh left';

my $long = "a" x 300;
my $j = ($long ~ "b") ~ "c";
is ($j.chars, $long.chars), (302, 300), 'past the strand threshold, the source untouched';

my $e = ("e" ~ "x") ~ "\x[301]";
is $e, "ex\x[301]", 'a combining mark appended in place';
is $e.chars, 2, 'and normalized as one grapheme';

my @parts = (1..3).map({ "p" ~ $_ ~ "-" ~ $_ });
is @parts.join(","), "p1-1,p2-2,p3-3", 'chains in a map block';
