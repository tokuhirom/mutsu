use Test;

# A slice assignment whose list is shorter than the slice.

plan 9;

my @source = 1, 2;
my @a;
my $result = (@a[^3] = @source);
is-deeply $result, $(1, 2, Any), 'the result of a slice assigned an array';
is-deeply @a, [1, 2, Any], '... and the array';
@source[0] = 9;
is-deeply @a[0], 1, '... which shares nothing with the source';
my Int @ints;
is-deeply (@ints[0..2] = @source).List, (9, 2, Int), 'a typed array gets its type object';
my @d is default(4);
is-deeply (@d[^3] = @source).List, (9, 2, 4), 'an array with a default gets that';
my %h;
is-deeply (%h<a b c> = @source).List, (9, 2, Any), 'a hash slice';

my %lists;
%lists<b a> = (3, 4), 5;
is %lists<b>.raku, '$(3, 4)', 'a List stored in a hash slice is one item';
is %lists.raku, '{:a(5), :b($(3, 4))}', '... in the hash too';
my @seen;
@seen.push($_) for %lists<b>;
is @seen.elems, 1, '... which `for` reads as one';
