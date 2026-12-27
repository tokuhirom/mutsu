use v6;
use Test;

# `<|w>` is the only boundary that checks anything in 6.d.

plan 6;

ok  'ab' ~~ / a <|foo> b /, 'an unknown boundary matches anywhere';
ok  'ab' ~~ / a <?|b> b /, '... with a ?';
nok 'ab' ~~ / a <!|b> b /, '... and nowhere with a !';
nok 'ab' ~~ / a <?|w> b /, '<?|w>';
nok 'ab' ~~ / a <.|w> b /, '<.|w>';
ok  'ab' ~~ / a <|w-x> b /, 'a name that starts with w';
