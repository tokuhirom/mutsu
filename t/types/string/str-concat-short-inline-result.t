use Test;

# A short ASCII `~` result is stored inline in its string body (one
# allocation instead of two). Every observable answer must be the one a
# buffer-backed string gives: the text, its length, appends to it, NFC
# composition across the seam, and the boundary where the inline form stops.

plan 16;

my $a = "abc";
my $b = "def";
my $s = $a ~ $b;
is $s, 'abcdef', 'two short Str';
is $s.chars, 6, 'its length';
is $a ~ 42, 'abc42', 'Str ~ Int';
is 42 ~ $a, '42abc', 'Int ~ Str';
is -7 ~ $a, '-7abc', 'a negative Int';

my $x = 'a' x 15;
my $y = 'b' x 15;
is ($x ~ $y).chars, 30, 'exactly 30 bytes';
is ($x ~ $y ~ 'c').chars, 31, 'one past the inline size';
is $x ~ $y ~ 'c', ('a' x 15) ~ ('b' x 15) ~ 'c', 'its text';

is 'e' ~ "\x[301]", "\x[e9]", 'a combining mark still composes across the seam';
is ('e' ~ "\x[301]").chars, 1, 'one grapheme';

my $g = $a ~ $b;
$g ~= 'ghi';
is $g, 'abcdefghi', 'append to a short result';
$g ~= 'x' x 40;
is $g.chars, 49, 'append past the inline size';

my $orig = $a ~ $b;
my $copy = $orig;
$copy ~= '!';
is $orig, 'abcdef', 'an append to a copy leaves the original';
is $copy, 'abcdef!', 'and changes the copy';

class C { has $.v = 'a'; method m() { $!v ~ 'x' } }
my $o = C.new;
my $t = '';
my int $i = 0;
while $i < 2000 { $t = $o.m(); $i = $i + 1 }
is $t, 'ax', 'a method kernel result in a hot loop';

my $acc = $a ~ $b;
my int $j = 0;
while $j < 2000 { $acc ~= 'z'; $j = $j + 1 }
is $acc.chars, 2006, 'a hot append loop that starts from a short result';
