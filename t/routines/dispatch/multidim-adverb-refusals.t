use v6.d;
use Test;

# Adverbs on `[;]` and `{;}` that have no candidate (6.d), and subscripts that
# walk into a value that is no container. Every answer was checked with rakudo.

plan 27;

my @a = [1, 2], [3, 4];
my %h = a => { b => 1, c => 2 }, d => { b => 3 };

throws-like { @a[0;1]:exists:delete }, X::Multi::NoMatch, '[;] takes one adverb';
throws-like { @a[0;1]:k:v }, X::Multi::NoMatch, '[;] with :k:v';
throws-like { @a[0;1]:kv:!delete }, X::Multi::NoMatch, 'a false second adverb counts too';
throws-like { %h{"a";"b"}:k }, X::Multi::NoMatch, '{;} does not take :k';
throws-like { %h{"a";"b"}:exists:delete }, X::Multi::NoMatch, '{;} takes no two adverbs';
is-deeply @a, [[1, 2], [3, 4]], 'the refused subscripts deleted nothing';
is-deeply %h{"a";"b"}:exists, True, 'a lone :exists is fine';
is-deeply @a[0;1]:kv, ((0, 1), 2), 'a lone :kv is fine';

my %shaped{Str;Int};
%shaped{"x";1} = 5;
is %shaped{"x";1}:v, 5, 'a shaped hash takes the adverbs';

my %s = i => 4, u => Int, l => (1, 2), a => [1, 2];
sub message($value) { $value.head.exception.message }
is message(%s{"i";"y"}), 'Type Int does not support associative indexing.', 'a key below an Int';
is message(%s{"l";0}), 'Type List does not support associative indexing.', 'a key below a List';
is message(%s{"a";0}), 'Type Array does not support associative indexing.', 'a key below an Array';
is-deeply %s{"u";"y"}, (Any,), 'a key below a type object';
is-deeply %s{"a";0}:exists, False, ':exists of a key below an Array';
throws-like { %s{"i";"y"} = 3 }, X::AdHoc, message => /'does not support associative'/,
    'a store below an Int';
is-deeply %s<i>, 4, 'and the Int stays';

class Keyed { method AT-KEY($key) { "<$key>" } }
my %o = k => Keyed.new, s => set(<q>);
is-deeply %o{"k";"z"}, ("<z>",), "an object's own AT-KEY";
is-deeply %o{"s";"q"}, (True,), 'a key below a Set';

my @m = [{ x => 1 },], 7;
is-deeply @m[0;0;0], { x => 1 }, 'index 0 below a hash is the hash';
throws-like { @m[0;0;1].sink }, X::OutOfRange, 'and index 1 is out of range';
is @m[1;0], 7, 'index 0 below an Int';
is-deeply @m[1;0]:exists, True, 'which exists';
is-deeply @m[1;1]:exists, False, 'and index 1 does not';
@m[1;0] = 8;
is @m[1], 8, 'a store at index 0 below an Int';
throws-like { @m[1;1] = 9 }, X::OutOfRange, 'a store at index 1';

is-deeply %h{**}, Any, '%h{**} reads a key before 6.e';
is-deeply @a[**].^name, 'Seq', '@a[**] is a Seq';
