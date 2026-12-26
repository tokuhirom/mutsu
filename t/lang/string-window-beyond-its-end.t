use Test;

# The window `substr-rw` hands out keeps the length it was asked for.

plan 13;

my $s = 'gorch ding';
my $r := $s.substr-rw(1, 4);
$r = 'abcd';
$r = 'q';
is $s, 'gq ding', 'a second store replaces the same window of the original string';
is $r, 'q di', 'and the window still reads four characters';

$s = 'gorch ding';
my $tail := $s.substr-rw(5, 100);
$tail = 'longer';
is $tail, 'longer', 'a window past the end reads what was stored';
is $s, 'gorchlonger', 'and the string got it';
$tail = 'x';
is $s, 'gorchx', 'stored again';

$s = 'gorch ding';
my $rest := $s.substr-rw(2);
$rest = 'q' x 12;
is $s, 'go' ~ 'q' x 12, 'without a length';
$rest = '1';
is $s, 'go1', 'stored again';

$s = 'gorch ding';
my $by-range := $s.substr-rw(1..4);
$by-range = 'q';
is $s, 'gq ding', 'a Range';

$s = 'gorch ding';
my $from-end := $s.substr-rw(*-4);
$from-end = 'q';
is $s, 'gorch q', 'from the end';

$s = 'gorch ding';
my $first := $s.substr-rw(0, 5);
$s = 'abc';
is $first, 'abc', 'a store to the variable shows in the window';
$first = 'xy';
is $s, 'xy ding', 'a store to the window starts from the original string';

$s = 'gorch ding';
my $routine := substr-rw($s, 1, 4);
$routine = 'abcd';
is $s, 'gabcd ding', 'the routine';
$routine = 'q';
is $s, 'gq ding', 'and stored again';
