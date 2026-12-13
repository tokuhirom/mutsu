use Test;

# A whatever subscript is a slice of every element, so its adverb forms
# yield a list even when the container holds one element (#22064). Each
# expected value is rakudo 2026.11's.

plan 12;

my %h = baz => 1;
is-deeply (%h{*}:k), ("baz",), '%h{*}:k';
is-deeply (%h{*}:p), (:baz(1),), '%h{*}:p';
is-deeply (%h{*}:kv), ("baz", 1), '%h{*}:kv';
is-deeply (%h{*}:v), (1,), '%h{*}:v';
is-deeply (%h{*}:!k), ("baz",), '%h{*}:!k';

my @a = 5;
is-deeply (@a[*]:k), (0,), '@a[*]:k';
is-deeply (@a[*]:p), (0 => 5,), '@a[*]:p';

my %d = baz => 1;
is-deeply (%d{*}:k:delete), ("baz",), '%d{*}:k:delete';
is %d.elems, 0, '... and deletes';

my %j = a => 1;
my @n := %j{*}:k;
is-deeply @n, ("a",), 'binds to a @ variable';

is-deeply (%h<baz>:k), "baz", 'a single key is still a bare key';
my %e;
is-deeply (%e{*}:k), (), 'an empty hash gives an empty list';
