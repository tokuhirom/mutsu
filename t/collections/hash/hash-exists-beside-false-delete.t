use v6;
use Test;

# #24491: with a `:!delete`, `:exists` with `:kv` or `:p` for one key answers
# as it does with a `:delete`, and deletes nothing.

plan 12;

my %h = :1a, :2b;
my $no = False;
is-deeply (%h<e>:!delete:!exists:!kv), ('e', True), ':!exists:!kv, missing';
is-deeply (%h<a>:!delete:!exists:!kv), ('a', False), ':!exists:!kv, there';
is-deeply (%h<e>:!delete:exists:!kv), ('e', False), ':exists:!kv, missing';
is-deeply (%h<a>:!delete:exists:!p), (a => True), ':exists:!p, there';
is-deeply (%h<e>:!delete:exists:!p), (e => False), ':exists:!p, missing';
is-deeply (%h<e>:!delete:!exists:p), (), ':!exists:p, missing';
is-deeply (%h<e>:!delete:!exists:kv), (), ':!exists:kv, missing';
is-deeply (%h<a>:!delete:!exists:kv), ('a', False), ':!exists:kv, there';
is-deeply (%h<a>:delete($no):exists:!kv), ('a', True), 'a :delete that is false at run time';
is-deeply (%h<a>:!delete:exists), True, 'no value adverb';
my @a = 1, 2;
is-deeply (@a[0, 5]:!delete:exists:!p), (0 => True, 5 => False), 'an array slice';
is-deeply %h, { a => 1, b => 2 }, 'nothing was deleted';
