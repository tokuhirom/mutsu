use Test;

# `.grep({...}).map({...})`: blocks that have no effect may run over the whole
# list one after the other; any that has one takes turns with the others, one
# element at a time.

plan 12;

my %h = 1 => 'one', 2 => 'two', 3 => 0;
my @ids = 3, 1, 5, 2;

is-deeply @ids.grep({ %h{$_}:exists }).map({ %h{$_} }).List, (0, 'one', 'two'),
    'an :exists grep and a lookup';
is-deeply @ids.sort.grep({ %h{$_}:exists }).map({ %h{$_} }).grep(*.defined).List,
    ('one', 'two', 0), 'three stages';
is @ids.map({ %h{$_} }).grep(*.defined).map({ "<$_>" }).join, '<0><one><two>',
    'a lookup, a test and a string';

my $log = '';
@ids.grep({ $log ~= "g$_"; True }).map({ $log ~= "m$_" }).List.elems;
is $log, 'g3m3g1m1g5m5g2m2', 'two blocks with an effect take turns';

my $seen = 0;
is-deeply @ids.grep({ $seen++; True }).map({ +$seen }).List, (1, 2, 3, 4),
    'a block that reads what the one before it counted';
$seen = 0;
is-deeply @ids.map({ +$seen }).map({ $seen++; $_ }).List, (0, 1, 2, 3),
    'a block that reads what the one after it counted';
$seen = 0;
is-deeply @ids.map({ $seen++; $_ }).grep({ $_ > 0 }).map({ +$seen }).List, (1, 2, 3, 4),
    'an effect two stages away';

my %gone = 1 => 'x', 2 => 'y';
is-deeply (1, 1, 2).grep({ %gone{$_}:exists }).map({ %gone{$_}:delete }).List, ('x', 'y'),
    'a :delete is an effect';

my $order = '';
my $reads = 0;
my @proxied = 1, 2;
@proxied[1] := Proxy.new(
    FETCH => method () { $order ~= 'F'; 2 },
    STORE => method ($) { });
is-deeply @proxied.grep({ $_ > 0 }).map({ $_ + 1 }).List, (2, 3), 'an array with a Proxy';
ok $order.chars > 0, '... whose FETCH ran';

is @ids.grep({ $_ > 1 }).map({ $_ * 2 }).head, 6, 'one element of a chain';
is-deeply (gather for @ids.grep({ %h{$_}:exists }).map({ %h{$_} }) { take $_ }).List,
    (0, 'one', 'two'), 'a loop over a chain';
