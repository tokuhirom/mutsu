use Test;

# `Numeric.ACCEPTS` and `Str.ACCEPTS` ask the object for its `.Numeric` and
# `.Str`, which may be the accessor of an attribute (RakuLaws, S02-types).

plan 14;

class Both { has $.Numeric; has $.Str }
my $both = Both.new(Numeric => 3, Str => '3');

ok $both ~~ 3, 'an Int';
nok $both ~~ 4, 'another Int';
ok $both ~~ 3.0, 'a Rat';
ok $both ~~ 3e0, 'a Num';
ok $both ~~ 3+0i, 'a Complex';
ok $both ~~ '3', 'a Str';
nok $both ~~ '4', 'another Str';
ok $both ~~ <3>, 'an allomorph';
nok Both.new(Numeric => 3, Str => '4') ~~ <3>, 'an allomorph wants the text too';
nok Both.new(Numeric => 4, Str => '3') ~~ <3>, 'an allomorph wants the number too';
is (do given $both { when 3 { 'three' }; default { 'none' } }), 'three', 'when with a number';
is (do given $both { when '3' { 'three' }; default { 'none' } }), 'three', 'when with a string';

class Hidden { has $!Numeric = 3; has $!Str = '3' }
nok (try Hidden.new ~~ 3), 'a private attribute has no accessor';
nok Hidden.new ~~ '3', 'nor for a string';
