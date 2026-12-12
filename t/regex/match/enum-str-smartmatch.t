use Test;

plan 9;

enum State <Unknown Allowed>;
enum Color (Red => 'rouge');

my $state = State::Allowed;
ok $state ~~ 'Allowed', 'a Str matches the name of an Int-backed enum value';
nok $state ~~ '1', 'a Str compares the enum string form';
ok $state ~~ 1, 'an Int matcher still compares the numeric value';
ok 'Allowed'.ACCEPTS($state), 'Str.ACCEPTS uses the same comparison';
ok so $state ~~ any(<Unknown Allowed>), 'a junction matches the enum string form';
nok so $state ~~ any(<Unknown Denied>), 'a junction can reject the enum string form';
is (do given $state { when 'Allowed' { 'matched' }; default { 'missed' } }),
    'matched', 'when with a Str also matches the enum string form';

ok Color::Red ~~ 'rouge', 'a Str-backed enum stringifies to its value';
nok Color::Red ~~ 'Red', 'the name is distinct from a Str enum value';
