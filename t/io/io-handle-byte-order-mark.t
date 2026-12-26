use Test;

# A UTF-8 byte order mark at the start of a file is no character of its text.

plan 14;

my $only = $*TMPDIR.add("mutsu-bom-only-$*PID");
my $text = $*TMPDIR.add("mutsu-bom-text-$*PID");
LEAVE { .unlink for $only, $text }
$only.spurt: Buf.new(0xEF, 0xBB, 0xBF);
$text.spurt: Buf.new(0xEF, 0xBB, 0xBF, |"abc\nd\n".encode);

nok $only.open.get.defined, '.get of a file that is only a mark';
is-deeply $only.open.lines.List, (), '.lines';
is $only.slurp, '', '.slurp';
is $only.open.slurp, '', '.slurp of the handle';
nok $only.open.eof, '.eof before a read';

is $text.open.get, 'abc', '.get';
is $text.open.getc, 'a', '.getc';
is $text.open.readchars(2), 'ab', '.readchars';
is $text.open.lines.join('|'), 'abc|d', '.lines of text';
given $text.open {
    .get;
    .seek(0);
    is .get, 'abc', '.get after a seek to the start';
    .close;
}
is $text.open(:bin).read(3), Buf.new(0xEF, 0xBB, 0xBF), 'a binary handle keeps it';
is $only.open(:enc<latin1>).get, "\xEF\xBB\xBF", 'another encoding keeps it';
nok $only.open.getc.defined, '.getc answers no character';
nok $only.open.readchars(1).defined, '.readchars answers none';
