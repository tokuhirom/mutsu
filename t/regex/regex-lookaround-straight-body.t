use Test;

# A look-around whose body is straight (one-grapheme atoms one after another:
# literals and classes) is answered by its atoms without a nested engine run.
# Its answers must be the run's: grapheme clusters (a base with its marks,
# `\r\n`) are atoms of their own, `:i` and `:m` apply, and a look-behind is
# matched over the reversed subject as rakudo does. Expected values are
# rakudo's.

my @cases =
    ('price=42',        rx/ <?after 'price='> \d+ /, '6..8'),
    ('price=42',        rx/ <!after 'price='> \d+ /, '7..8'),
    ('USD9USD',         rx/ 'USD' <!after \d> /, '0..3'),
    ("pre\x[301]=42",   rx/ <?after 'e='> \d /, 'no'),
    ("pe\x[301]=42",    rx/ <?after "e\x[301]="> \d /, '3..4'),
    ("e\x[301]x",       rx/ <?after e> x /, 'no'),
    ("e\x[301]x",       rx/ <!after e> x /, '1..2'),
    ("ab\x[301]c",      rx/ a <?before b> /, 'no'),
    ("ab\x[301]c",      rx/ a <!before b> /, '0..1'),
    ("ab\x[301]c",      rx/ a <?before "b\x[301]"> /, '0..1'),
    ("a\r\nb",          rx/ <?after \r> b /, 'no'),
    ("a\r\nb",          rx/ <?after \n> b /, '2..3'),
    ("a\r\nb",          rx/ <?after "\r\n"> b /, '2..3'),
    ("a\r\nb",          rx/ a <?before \r> /, 'no'),
    ("a\r\nb",          rx/ a <?before "\r\n"> /, '0..1'),
    ('PRICE=7',         rx:i/ <?after 'price='> \d /, '6..7'),
    ('PRICE=7',         rx/ :i <?before 'price'> \w /, '0..1'),
    ("x\x[301]y",       rx:m/ <?after x> y /, '1..2'),
    ("x\x[301]y",       rx:m/ <?before 'xy'> . /, '0..1'),
    ('ab',              rx/ <?after 'xab'> /, 'no'),
    ('ab',              rx/ <?before 'abc'> /, 'no'),
    ('',                rx/ <!after a> /, '0..0'),
    ('',                rx/ <?before a> /, 'no'),
    ('éa',              rx/ <?after 'é'> a /, '1..2'),
    ("日本語x",          rx/ <?after '本語'> x /, '3..4'),
    ("日本語x",          rx/ <?before '本語'> . /, '1..2'),
    ('a1b2',            rx/ <?after <[a..z]> \d> . /, '2..3'),
    ('a1b2',            rx/ <!before <[0..9]> <[a..z]>> \w /, '0..1'),
;

plan +@cases;

for @cases -> ($s, $rx, $want) {
    my $m = $s ~~ $rx;
    is ($m ?? "{$m.from}..{$m.to}" !! 'no'), $want, "{$s.raku} ~~ {$rx.raku}";
}
