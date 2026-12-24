use Test;

plan 14;

# an IO::Path is Cool: a number matches the number its text is
ok 5.IO ~~ 5, 'an Int';
ok "05".IO ~~ 5, 'another text of the same number';
nok 5.IO ~~ 6, 'another Int';
nok "x".IO ~~ 5, 'a text that is no number';
ok "5.5".IO ~~ 5.5, 'a Rat';
ok "5.5".IO ~~ 5.5e0, 'a Num';
ok 5.IO ~~ 5+0i, 'a Complex';
ok 5.IO ~~ <5>, 'an allomorph';
ok 5.IO ~~ 4..6, 'a Range';
nok 5.IO ~~ 6..7, 'a Range without it';
ok 5 ~~ 5.IO, 'the path a number names';
ok 5.IO ~~ 5.IO, 'the same path';
is (5.IO, 6.IO).grep(6).elems, 1, 'grep';
is do { given "5".IO { when 5 { "five" }; default { "other" } } }, 'five', 'when';
