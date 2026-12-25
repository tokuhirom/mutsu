use Test;

# `.hash` of a Blob or a Uni, and a Blob beside another value (#24117).

my $buf = Buf.new(1, 2);
is-deeply $buf.hash, %(1 => 2), 'Buf.hash';
is-deeply $buf.Hash, %(1 => 2), 'Buf.Hash';
is-deeply Blob.new.Hash, %(), 'an empty Blob';
is-deeply Uni.new(97, 98).Hash, %(97 => 98), 'Uni.Hash';
throws-like { Blob.new(1, 2, 3).Hash }, X::Hash::Store::OddNumber, 'an odd number of elements';
throws-like { $buf.Map }, X::Hash::Store::OddNumber, 'one item to .Map';

throws-like { $buf cmp 2 }, X::Buf::AsStr, 'cmp a number';
throws-like { 'a' cmp $buf }, X::Buf::AsStr, 'a string cmp it';
throws-like { $buf max 2 }, X::Buf::AsStr, 'max';
is $buf cmp Buf.new(1, 3), Less, 'cmp a Buf';
is $buf cmp Inf, Less, 'cmp Inf';
is 'ab'.encode cmp 'ab', Same, 'an encoded string has a string';

done-testing;
