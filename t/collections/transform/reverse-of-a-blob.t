use Test;

plan 7;

# `reverse($blob)` reverses the bytes, as `$blob.reverse` does (#25612).

my $blob = Blob.new(1, 2, 3);
is-deeply reverse($blob), Blob.new(3, 2, 1), 'a Blob in a variable';
is-deeply $blob, Blob.new(1, 2, 3), '... which stays as it is';
is-deeply reverse(Buf.new(1, 2)), Buf.new(2, 1), 'a Buf';
is-deeply reverse(Buf[uint16].new(1, 2)), Buf[uint16].new(2, 1), 'a Buf of another width';
is reverse(blob8.new).elems, 0, 'an empty Blob';
my @blobs = Blob.new(1, 2), Blob.new(3);
is-deeply reverse(@blobs).List, (Blob.new(3), Blob.new(1, 2)), 'the Blobs in an array are items';
is-deeply reverse(Blob.new(1, 2), 3).List, (3, Blob.new(1, 2)), '... and those among other arguments';
