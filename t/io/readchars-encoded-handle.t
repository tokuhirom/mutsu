use v6;
use Test;

# `.readchars` and `.getc` of a handle that is not UTF-8 read characters of
# the handle's encoding (#24812).

plan 21;

my $file = $*TMPDIR.add("readchars-encoded-{$*PID}-{(^1_000_000).pick}");
LEAVE { $file.unlink if $file }

sub handle(Blob $bytes, $enc) {
    $file.spurt($bytes);
    $file.open(:$enc)
}

given handle(Blob.new(0x61, 0x62, 0xe9, 0xe8, 0x63, 0x64), 'latin1') {
    is .readchars(3), 'abé', 'the characters asked for';
    is .tell, 3, 'nothing more is consumed';
    is .getc, 'è', '.getc goes on from there';
    is .readchars, 'cd', 'the rest';
    is .readchars(1), '', 'nothing at the end';
    .close;
}

given handle(Blob.new("ab\r\ncd\r\n\rx".encode('latin1').list), 'latin1') {
    is .readchars(3), "ab\n", 'a CRLF at the end of the count is one character';
    is .tell, 4, 'and is consumed as a whole';
    is .readchars(1), 'c', 'the next character';
    is .readchars(3), "d\n\r", 'a CRLF within the count is one character';
    is .readchars, 'x', 'what follows a lone CR stays';
    .close;
}

for 'windows-932' => "aあいz", 'gb18030' => "a中文z" -> (:key($enc), :value($text)) {
    given handle($text.encode($enc), $enc) {
        is .readchars(2), $text.substr(0, 2), "$enc: two characters";
        is .getc, $text.substr(2, 1), "$enc: .getc";
        is .readchars, 'z', "$enc: the rest";
        .close;
    }
}

given handle(Blob.new(0x61, 0xe9), 'ascii') {
    is .readchars(1), 'a', 'ascii: a character';
    throws-like { .readchars(1) }, Exception, 'ascii: a byte off a handle',
        message => 'Will not decode invalid ASCII (code point (233) > 127 found)';
    .close;
}
throws-like { $file.slurp(:enc<ascii>) }, Exception, 'ascii: a whole file',
    message => 'Will not decode invalid ASCII (code point (-23) < 0 found)';
throws-like { Blob.new(0xe9).decode('ascii') }, Exception, 'ascii: a Blob',
    message => 'Will not decode invalid ASCII (code point (-23) < 0 found)';

given handle("aé中".encode('utf16le'), 'utf16le') {
    is .getc, 'a', 'utf16: .getc';
    .close;
}
