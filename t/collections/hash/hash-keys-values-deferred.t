use Test;

# A hash's `.keys` / `.values` is a deferred Seq, like Rakudo's mappy
# iterator: `.elems` counts without copying, and the first read sees the
# hash as it then stands.

plan 16;

my %h = a => 1, b => 2, c => 3;

is %h.keys.elems, 3, '.keys.elems';
is %h.values.elems, 3, '.values.elems';
is-deeply %h.keys.sort.List, <a b c>, '.keys reads every key';
is-deeply %h.values.sort.List, (1, 2, 3), '.values reads every value';
is [+](%h.values), 6, 'reduce over .values';

my $k = %h.keys;
is $k.elems, 3, 'an unread .keys counts';
is-deeply $k.sort.List, <a b c>, 'and can still be read after .elems';
is-deeply $k.sort.List, <a b c>, 'and read again';

my $live = %h.keys;
%h<d> = 4;
is-deeply $live.sort.List, <a b c d>, 'the first read sees a later store';

my $counted = %h.keys;
%h<e> = 5;
is $counted.elems, 5, '.elems agrees with what the first read sees';

my %del = x => 1, y => 2, z => 3;
for %del.keys -> $key { %del{$key}:delete if $key ne 'y' }
is-deeply %del.keys.List, ('y',), 'deleting while iterating .keys';

my %typed{Any} = 1 => 'one', 2 => 'two';
is-deeply %typed.keys.sort.List, (1, 2), 'an object hash yields its key objects';
is %typed.keys.elems, 2, 'and counts them';

my %empty;
is %empty.keys.elems, 0, 'an empty hash';

my @a = 10, 20, 30;
is @a.keys.elems, 3, '@a.keys.elems';
my $ak = @a.keys;
@a.push(40);
is $ak.elems, 3, 'an Array .keys counts the elements at the call';
