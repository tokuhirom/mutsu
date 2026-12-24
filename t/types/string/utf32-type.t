use Test;

# The utf32 type (#23510).

plan 8;

my $u = utf32.new(65, 66);
is utf32.^name, 'utf32', 'its name';
is $u.elems, 2, 'its elements';
is $u[1], 66, 'one of them';
is $u.gist, 'utf32:0x<00000041 00000042>', '.gist';
is $u.raku, 'utf32.new(65,66)', '.raku';
is utf32.of.^name, 'uint32', '.of';
ok $u ~~ Blob, 'it is a Blob';
sub f(utf32 $x) { $x.elems }
is f($u), 2, 'a parameter type';
