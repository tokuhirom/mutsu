use Test;

# ADR-19693 stage 4: a sigilless (`\v`) or `is raw` parameter whose argument
# is an `@`/`%` variable, directly or relayed through an `@` parameter, holds
# that variable's own node. A whole-aggregate store through it is the node's
# in-place STORE, so every alias of the variable sees it and nothing is
# written back by name at exit.

plan 11;

my @a = 1, 2;
my $alias = @a;

sub list-store(\v) { v = 7, 8 }
list-store(@a);
is-deeply @a, [7, 8], 'a list store through \v reaches the caller';
is-deeply $alias, [7, 8], '...and every alias of the array';

sub item-store(\v) { v = 5 }
item-store(@a);
is-deeply @a, [5], 'an item store through \v is a one-element STORE';

sub raw-push($v is raw) { $v.push(3); $v.WHICH eq @a.WHICH }
ok raw-push(@a), 'an is raw parameter is the caller-s array';
is-deeply @a, [5, 3], 'and its push reaches the caller';

sub inner(\v) { v = 'x', 'y' }
sub outer(@p) { inner(@p) }
outer(@a);
is-deeply @a, ['x', 'y'], 'relayed through an @ parameter';
is-deeply $alias, ['x', 'y'], '...still the same node';

my %h = a => 1;
my $h-alias = %h;
sub hash-store(\h) { h = (b => 2); h.WHICH eq %h.WHICH }
ok hash-store(%h), 'a sigilless parameter is the caller-s hash';
is-deeply %h, {b => 2}, 'a hash store reaches the caller';
is-deeply $h-alias, {b => 2}, '...and every alias of the hash';

role R { method r { 'R' } }
sub mix(\v) { v does R }
my @m = 1;
mix(@m);
ok @m ~~ R, 'does on the parameter still reaches the caller variable';
