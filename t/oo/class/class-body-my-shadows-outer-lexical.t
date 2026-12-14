use v6;
use Test;

# A `my class` body's own `my` is a fresh variable scoped to the body, even
# when a routine around the class also reads a same-named file-scope
# variable (#22043). The body's variable must neither overwrite the outer one
# nor be hidden from the class's methods by it.

plan 8;

my $y = 7;

sub q($x) { my class H { my $y = $x; method m { $y } }; H.m ~ "/" ~ $y }
is q(1), '1/7', 'the method reads the body variable, the routine the outer one';
is q(2), '2/7', 'a second entry reads its own body variable';
is $y, 7, 'the outer variable is untouched';

sub typed($x) { my class T { my Int $y = $x; method m { $y } }; T.m ~ "/" ~ $y }
is typed(3), '3/7', 'a typed body variable behaves the same';
is $y, 7, 'and leaves the outer variable alone';

sub reads-first() { my $seen = $y; my class R { my Int $y = 4; method m { 1 } }; $seen ~ "/" ~ $y }
is reads-first(), '7/7', 'a routine reading the outer name before the class keeps it';
is $y, 7, 'the body declaration did not store through the outer cell';

sub plain($x) { my class P { my $w = $x; method m { $w } }; P.m }
is plain(5) ~ plain(6), '56', 'a body variable with no outer namesake still works';
