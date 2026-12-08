use Test;
plan 7;

my %hash = a => 1;
my $from-list = %hash.list[0];
is $from-list.value, 1, 'Hash.list exposes a Pair';
$from-list.value = 7;
is %hash<a>, 7, 'Hash.list Pair keeps its element cell';

my $from-List = %hash.List[0];
$from-List.value = 9;
is %hash<a>, 9, 'Hash.List Pair keeps the same element cell';

my $method = 'list';
is %hash."$method"()[0].value, 9, 'dynamic method name reaches the Hash row';

my $map = Map.new(a => 3);
is $map.list[0].value, 3, 'immutable Map still uses its Map row';

class CustomHash is Hash {
    method list { 'custom' }
}
is CustomHash.new(a => 1).list, 'custom', 'a subclass method wins over the Hash row';
is CustomHash.new(a => 1).List[0].value, 1, 'inherited Hash.List still reads pairs';
