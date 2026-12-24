use v6.e.PREVIEW;
use Test;

# The adverb rules of a multi-dimensional subscript in 6.e, checked with rakudo.

plan 17;

my @a = [1, 2], [3, 4];
my %h = a => { b => 1 };

throws-like { @a[0;1]:k:v }, X::Adverb, message => /'Unsupported combination of adverbs' .* 'k' .* 'v'/,
    'two value adverbs';
throws-like { @a[0;1]:exists:k }, X::Adverb, ':exists:k';
throws-like { %h{"a";"b"}:exists:v }, X::Adverb, ':exists:v';
throws-like { %h{"a";"b"}:!exists:kv }, X::Adverb, ':!exists:kv';
throws-like { @a[0;1]:!exists:delete }, X::Adverb, ':!exists:delete';
is-deeply @a, [[1, 2], [3, 4]], 'the refused subscripts deleted nothing';
is-deeply @a[0;1]:kv:!p, ((0, 1), 2), 'a false adverb beside another is dropped';
is-deeply @a[0;1]:!k:v, 2, 'also when it comes first';
is-deeply %h{"a";"b"}:exists:kv, (("a", "b"), True), ':exists:kv is fine';

is-deeply %h{**}:exists, (1,).Seq, '%h{**}:exists answers the values';
is-deeply %h{**}:!k, %h{**}:k, '%h{**}:!k is :k';
is-deeply %h{**}:delete, (1,).Seq, '%h{**}:delete answers the values';
is-deeply %h, (my % = a => { b => 1 }), 'and deletes nothing';
my %s = i => 4;
throws-like { %s{"i";"y"}.sink }, X::AdHoc, message => 'Type Int does not support associative indexing.',
    'a key below an Int';

# A false `:delete` known only at run time: the element itself, an `Any` in it
# included, exists, and a gap does not.
my @shaped[2;2];
@shaped[0;0] = 1;
@shaped[0;1] = Any;
my $no-delete = False;
is-deeply @shaped[0;1]:exists:delete($no-delete), True, 'an explicit Any exists';
is-deeply @shaped[0;1], Any, 'and stays';
my @gap;
@gap[0;1] = 5;
is-deeply @gap[0;0]:exists:delete($no-delete), False, 'a gap does not exist';
