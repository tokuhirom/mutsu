use Test;

# A consuming method on a Seq only the call holds reads it in place; one that
# something else holds is still seen consumed (#23291).

plan 9;

is-deeply (1, 2, 3).Seq.flat.Array, [1, 2, 3], 'a chain of temporaries';
is-deeply ((1, 2) Z (3, 4)).flat.Array.push(5), [1, 3, 2, 4, 5], 'zip, flat, Array';
is ((1, 2) Z (3, 4)).flat.join('-'), '1-3-2-4', 'zip, flat, join';

my $held = (1, 2, 3).Seq;
is $held.join(','), '1,2,3', 'a held Seq answers once';
throws-like { $held.join(',') }, X::Seq::Consumed, 'and is consumed';

my $cached = (1, 2, 3).Seq;
$cached.cache;
is $cached.join(','), '1,2,3', 'a cached one answers';
is $cached.join(','), '1,2,3', 'again';

sub twice(\s) { my $one = s.Array.elems; try s.Array; $one, $!.^name }
is-deeply twice((4, 5).Seq), (2, 'X::Seq::Consumed'), 'a parameter holds it too';

my @a = 1, 2;
my @b = @a.flat.Array;
@b[0] = 9;
is-deeply @a, [1, 2], 'the new array does not share the containers of the source';
