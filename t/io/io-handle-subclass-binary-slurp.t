use Test;

# A handle subclass with its own `READ` has no decoder until an encoding is
# set: `.slurp` answers the bytes.
plan 7;

class Bytes is IO::Handle {
    has Buf $.data;
    method READ($n) {
        my $chunk = $!data.subbuf(0, $n);
        $!data = $!data.subbuf($n min $!data.bytes);
        $chunk
    }
    method EOF { !$!data.bytes }
}
sub handle(*@bytes) { Bytes.new(data => Buf.new(@bytes)) }

my $raw = handle(0x61, 0xFF, 0x62).slurp;
does-ok $raw, Blob, 'bytes without an encoding';
is-deeply $raw.list, (0x61, 0xFF, 0x62), 'all of them';
does-ok handle(0x61).slurp(:bin), Blob, ':bin answers bytes';

my $text = handle(0x61, 0x62);
is $text.encoding, 'utf8', 'the default encoding is utf8';
$text.encoding('utf8');
is $text.slurp, 'ab', 'text once an encoding is set';

my $both = handle(0x61, 0xFF);
$both.encoding('utf8');
does-ok $both.slurp(:bin), Blob, ':bin after an encoding';

my $binary = handle(0x61, 0xFF);
$binary.encoding(Nil);
does-ok $binary.slurp, Blob, 'encoding(Nil) makes it binary';
