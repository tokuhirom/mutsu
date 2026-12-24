use Test;

# A string literal parameter accepts an allomorph spelled that way (#23531).

plan 6;

multi f("5") { 'literal' }
multi f($)   { 'other' }

is f("5"), 'literal', 'the string itself';
is f(<5>), 'literal', 'an allomorph of that text';
is f(<05>), 'other', 'not one of another text';
is f(5), 'other', 'nor the number';

sub only("5") { 'ok' }
is only(<5>), 'ok', 'a sub that is no multi binds it too';
is (-> "5" { 'block' })(<5>), 'block', 'and so does a pointy block';
