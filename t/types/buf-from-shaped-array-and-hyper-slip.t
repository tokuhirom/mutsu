use Test;

# #23544 (PDF): a Buf made from a multi-dimensional array takes its leaves.
# #23545 (RSV): `|<<` gives the elements of each Blob of a list.

plan 14;

my uint64 @shaped[2;2] = (1, 2), (3, 4);
is-deeply blob64.new(@shaped), blob64.new(1, 2, 3, 4), 'Blob.new of a shaped array';
my blob64 $in .= new: @shaped;
is-deeply $in, blob64.new(1, 2, 3, 4), 'the .= new: form';
my $held = @shaped;
is-deeply blob64.new($held), blob64.new(1, 2, 3, 4), 'held in a scalar';
throws-like { blob8.new([[1, 2], [3, 4]]) }, X::TypeCheck, 'an array of arrays is still refused';

is-deeply (|<< (blob8.new(1, 2), blob8.new(3))), (1, 2, 3), '|<< over Blobs';
is-deeply blob8.new(|<< (blob8.new(1, 2), blob8.new(3))), blob8.new(1, 2, 3), 'Blob.new of it';
is-deeply (blob8.new: |<< (blob8.new(1, 2), blob8.new(3)).map({ $_ })), blob8.new(1, 2, 3),
    'over a .map, in the colon form';
is-deeply (|<< (blob8.new, blob8.new)), (), 'empty Blobs give nothing';
is-deeply (|<< ((1, 2), (3, 4))), ($(1, 2), $(3, 4)), 'a list element stays one element';
is-deeply (|<< [1, 2]), [1, 2], 'an Array operand gives an Array';
is-deeply (|<< (slip(1, 2), 3)), (1, 2, 3), 'a Slip element is slipped';
is (|<< <a b>).^name, 'List', 'the answer is a List, not a Slip';

sub count(|c) { c.elems }
is count(|<< (1, 2)), 1, 'it is one argument';
is (join '-', |<< <x y z>), 'x-y-z', 'a slurpy flattens it';
