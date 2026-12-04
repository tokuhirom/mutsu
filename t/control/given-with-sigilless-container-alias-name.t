use Test;

# `with obj { ... }` over a sigilless parameter bound to a container aliases
# the topic to that container (#20155). The topic's `.VAR.name` is the
# caller's variable, the first time and on every later call, and writes
# through `$_` reach the caller's container (#20244 keeps this while it
# skips re-deriving the name of a container that already has one).

plan 8;

sub name-of(\obj) { with obj { return $_.VAR.name } }
sub store(\obj, $v) { with obj { $_ = $v } }
sub bump(\o) { with o { $_++ } }
sub given-store(\x, $v) { given x { $_ = $v } }

my $a = 1;
is name-of($a), '$a', 'the topic names the caller variable';
is name-of($a), '$a', 'and still does on a second call';
store($a, 42);
is $a, 42, 'a write through the topic reaches the caller variable';

my %h = k => 5;
is name-of(%h<k>), '%h', 'a hash element container names its hash';
store(%h<k>, 6);
is %h<k>, 6, 'a write through the topic reaches the hash element';

my @a = 1, 2;
bump(@a[1]);
is-deeply @a, [1, 3], 'an increment through the topic reaches the array element';
bump(@a[1]);
is-deeply @a, [1, 4], 'and does again on a second call';

my $c = 3;
given-store($c, 9);
is $c, 9, 'given over a sigilless container aliases it too';
