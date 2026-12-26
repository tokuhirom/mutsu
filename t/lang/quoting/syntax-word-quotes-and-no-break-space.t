use v6;
use Test;

# #24491: a no-break space is part of a word in every word quote.

plan 17;

my @spaces = "\x[A0]", "\x[2007]", "\x[202F]";
for @spaces -> $s {
    my $w = "a{$s}b";
    is-deeply EVAL("qw/$w c/"), ($w, 'c'), "qw and U+{$s.ord.base(16)}";
    is-deeply EVAL("qqw/$w c/"), ($w, 'c'), 'qqw';
    is-deeply EVAL("qww/$w c/"), ($w, 'c'), 'qww';
}
my $w = "a\x[A0]b";
is-deeply EVAL("Q:ww/$w c/"), ($w, 'c'), 'Q:ww';
my %h = $w => 1;
is EVAL("\%h<$w>"), 1, 'a subscript';
is EVAL("\"\%h<$w>\""), '1', 'a subscript in a string';
is EVAL("\"\%h«$w»\""), '1', 'a «» subscript in a string';
is-deeply qw/a  b	c/, <a b c>, 'a space and a tab end a word';
is-deeply «$w c», ($w, 'c'), 'an interpolated value in «»';
is-deeply qqww/z$w c/, ("z", $w, 'c'), 'a value beside text in qqww';
is-deeply qqw/$w c/, ($w, 'c'), 'an interpolated value in qqw';
