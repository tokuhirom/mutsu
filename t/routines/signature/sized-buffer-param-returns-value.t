use Test;

# A `$` parameter typed with a sized buffer alias (`buf8`, `blob16`, ...) binds
# the buffer itself, as `Buf[uint8]` does: a buffer is not Iterable, so the
# binder adds no read-only Scalar. Returning it hands back the buffer, so
# `$fh.write: f()` writes its bytes rather than its gist (#20199,
# Native::Packing t/read.t). Every answer is rakudo's; checked against it.

plan 8;

sub f(buf8 $buf = buf8.new) { $buf.push: 3; $buf }
is f().VAR.^name, 'Buf[uint8]', 'a defaulted buf8 parameter returns the buffer';

sub g(blob16 $b) { $b }
is g(blob16.new(1)).VAR.^name, 'Blob[uint16]', 'blob16';

sub h(buf64 $b) { $b }
is h(buf64.new(1)).VAR.^name, 'Buf[uint64]', 'buf64';

sub u(utf8 $b) { $b }
is u('a'.encode).VAR.^name, 'utf8', 'utf8 keeps its own type';

subset Bytes of buf8;
sub s(Bytes $b) { $b }
is s(buf8.new(1)).VAR.^name, 'Buf[uint8]', 'a subset of buf8';

sub l(List $l) { $l }
is l((1, 2)).VAR.^name, 'Scalar', 'an Iterable type still wraps';

my $path = $*TMPDIR.add("mutsu-20199-{$*PID}.bin");
LEAVE try $path.unlink;
my $fh = open $path, :w, :bin;
$fh.write: f();
$fh.close;
is $path.slurp(:bin).list, (3,), 'write of the returned buffer writes its bytes';
is $path.s, 1, '... and only them';
