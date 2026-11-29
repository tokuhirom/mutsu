use Test;
use nqp;

# A plain Hash, Array or List value's nominal type checks are remembered per
# (built-in type, type) like a plain scalar's. Every answer below must stay
# exactly what the full check gives, repeated so the second round is served
# from the memo, and containers that carry a type of their own must keep
# their own answers.

plan 14;

my %h = a => 1;
my @a = 1, 2;
my $l = (1, 2);

my @types = Bool, Str, Int, Enumeration, Associative, Positional, Iterable, Map, Hash, Array, List, Any, Mu, Cool, Seq;
sub row(\v) { @types.map({ nqp::istype(v, $_) ?? 1 !! 0 }).join }

my @first  = row(%h), row(@a), row($l<>);
my @second = row(%h), row(@a), row($l<>);
is @second, @first, 'the remembered answers are the full checks';
is row(%h), '000010111001110', 'a Hash';
is row(@a), '000001100111110', 'an Array';
is row($l<>), '000001100011110', 'a List';

# Containers held in a hash are itemized: they also answer Scalar.
my %doc = arr => [1, 2], hsh => { a => 1 };
my @item-types = |@types, Scalar;
sub irow(\v) { @item-types.map({ nqp::istype(v, $_) ?? 1 !! 0 }).join }
my @i1 = irow(%doc<arr>), irow(%doc<hsh>);
my @i2 = irow(%doc<arr>), irow(%doc<hsh>);
is @i2, @i1, 'itemized containers answer the same twice';
is irow(%doc<arr>), irow([1, 2]), 'an itemized Array';
is irow(%doc<hsh>), irow({ a => 1 }), 'an itemized Hash';

# Containers with a type of their own.
my Int @typed = 1, 2;
ok nqp::istype(@typed, Positional[Int]), 'a typed array is a Positional[Int]';
nok nqp::istype(@a, Positional[Int]), 'a plain array is not';
my int @native = 1, 2;
nok nqp::istype(@native, Array), 'a native array is no Array';
my %oh{Any} = 1 => 2;
ok nqp::istype(%oh, Hash), 'an object hash is a Hash';
my $m = Map.new('a', 1);
nok nqp::istype($m, Hash), 'a Map is no Hash';

# A role mixed into one container leaves plain ones alone.
role R { }
my @mixed = 1, 2;
@mixed does R;
ok nqp::istype(@mixed, R), 'a container with a role mixed in does it';
nok nqp::istype(@a, R), 'a plain array still does not';
