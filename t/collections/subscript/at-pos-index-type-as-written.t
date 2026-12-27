use v6;
use Test;

# An object with its own AT-POS is handed an index that is an Int as it was
# written, and the Int of any other index (#24736).

plan 16;

class Own does Positional {
    method AT-POS($index) { $index.raku }
    method EXISTS-POS($index) { $index === True }
    method ASSIGN-POS($index, $value) { @*seen.push: $index.raku }
    method BIND-POS($index, \value) { @*seen.push: $index.raku }
}
my enum Letter <A B>;
my $own = Own.new;

is $own[True], 'Bool::True', 'a Bool';
is $own[B], 'Letter::B', 'a member of an enum';
is $own[<3>], 'IntStr.new(3, "3")', 'an IntStr';
is $own[1.5], '1', 'a Rat';
is $own["2"], '2', 'a Str';
is $own[1e0], '1', 'a Num';
is-deeply $own[False, True], ('Bool::False', 'Bool::True'), 'a slice';
ok $own[True]:exists, 'EXISTS-POS with a Bool';
nok $own[1.5]:exists, 'EXISTS-POS with a Rat';

{
    my @*seen;
    $own[True] = 1;
    $own[1.5] = 2;
    $own[<4>] = 3;
    is @*seen.join(' '), 'Bool::True 1 IntStr.new(4, "4")', 'ASSIGN-POS';
}
{
    my @*seen;
    $own[True] := 1;
    $own[1.5] := 2;
    is @*seen.join(' '), 'Bool::True 1', 'BIND-POS';
}

role Reads { method AT-POS($index) { $index.raku } }
my $mixed = [1, 2] but Reads;
is $mixed[True], 'Bool::True', 'a role mixed into an Array';
is $mixed[1.5], '1', '... with a Rat';

my @array = 1, 2, 3;
is @array[True], 2, 'an Array with a Bool';
is @array[<2>], 3, 'an Array with an IntStr';
is @array[B], 2, 'an Array with a member of an enum';
