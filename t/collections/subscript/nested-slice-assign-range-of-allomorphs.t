use Test;

# https://github.com/tokuhirom/mutsu/issues/24547
# An assignment to a slice of a nested array stored nothing when the range
# started or ended at a value that is no Int.

plan 15;

{ my @a; my $c = <1>; @a[0][$c..^3] = 'a', 'b'; is-deeply @a, [[Any, 'a', 'b'],], 'an IntStr start vivifies' }
{ my @a = [1, 2, 3, 4],; @a[0][<1>..2] = 8, 9; is @a[0], [1, 8, 9, 4], 'an IntStr start' }
{ my @a = [1, 2, 3, 4],; @a[0][1..<2>] = 8, 9; is @a[0], [1, 8, 9, 4], 'an IntStr end' }
{ my @a = [1, 2, 3, 4],; @a[0][<1>..<2>] = 8, 9; is @a[0], [1, 8, 9, 4], 'both' }
{ my @a = [1, 2, 3, 4],; @a[0]["1"..2] = 8, 9; is @a[0], [1, 8, 9, 4], 'a Str start' }
{ my @a = [1, 2, 3, 4],; @a[0][<0>^..^3] = 8, 9; is @a[0], [1, 8, 9, 4], 'both ends excluded' }
{ my @a = [1, 2, 3, 4],; @a[0][1.2 .. 2.5] = 8, 9; is @a[0], [1, 8, 9, 4], 'a Rat start' }
{ my @a = [1, 2, 3, 4],; my $r = <1>..2; @a[0][|$r] = 8, 9; is @a[0], [1, 8, 9, 4], 'a slipped range' }
{ my @a = [1, 2, 3, 4],; @a[0][<1>..*] = 8, 9, 7; is @a[0], [1, 8, 9, 7], 'an open end' }
{ my %h = a => [1, 2, 3, 4]; %h<a>[<1>..^3] = 8, 9; is %h<a>, [1, 8, 9, 4], 'below a hash' }
{ my @a = [1, 2], [3, 4]; @a[<0>..1][0] = 8, 9; is-deeply @a, [(8, 9), [3, 4]], 'an element of such a slice' }
{ my @a = [[1, 2, 3, 4],],; @a[0][0][1..2] = 8, 9; is @a[0][0], [1, 8, 9, 4], 'three levels, Int ends' }
{ my @a = [[1, 2, 3, 4],],; @a[0][0][<1>..2] = 8, 9; is @a[0][0], [1, 8, 9, 4], 'three levels, an IntStr start' }
{ my %h; %h<a><b>[<1>..2] = 8, 9; is-deeply %h, {a => {b => [Any, 8, 9]}}, 'three levels below a hash' }
{ my @a = [1, 2, 3, 4],; is (@a[0][<1>..2] = 8, 9), (8, 9), 'the result' }
