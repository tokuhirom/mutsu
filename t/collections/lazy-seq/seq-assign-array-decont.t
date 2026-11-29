use Test;

# Assigning a Seq to an `@` variable copies element VALUES: element
# containers the Seq hands out (an aliasing `.grep` over an array) are
# decontainerized, and every other element is kept as it is.

plan 6;

my @src = 1..6;
my $h = @src.grep(* > 3);
my @vals = @$h;
is-deeply @vals, [4, 5, 6], 'the values of an aliasing grep';
@vals[0] = 40;
is @src[3], 4, 'writing the copy leaves the source alone';
@src[4] = 50;
is @vals[1], 5, 'writing the source leaves the copy alone';

my @mixed = (1, 'a', 2.5, (3, 4)).Seq;
is-deeply @mixed, [1, 'a', 2.5, (3, 4)], 'a Seq of mixed values';

my @empty = ().Seq;
is-deeply @empty, [], 'an empty Seq';

my @big = (1..10000).map(* + 1);
is @big[9999], 10001, 'a long Seq';
