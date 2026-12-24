use Test;

# A pipe from a child process hands out the bytes the child wrote, decoded in
# the pipe's encoding when they are read as text (#23573).

plan 44;

my $file = $*TMPDIR.add("pipe-output-bytes-$*PID");
END { .unlink with $file }
my $bytes = Blob.new(255, 111, 10, 254, 13, 10, 65);
$file.spurt($bytes);
sub cat(*%how) { run 'cat', ~$file, |%how }

is cat(:out, :bin).out.slurp.list, $bytes.list, ':bin';
is shell("cat $file", :out, :bin).out.slurp.list, $bytes.list, ':bin of a shell';
is cat(:out).out.slurp(:bin).list, $bytes.list, 'slurp(:bin) of a text pipe';
is (run 'sh', '-c', "cat $file >&2", :err, :bin).err.slurp.list, $bytes.list, ':err';
is (run 'sh', '-c', "cat $file >&2", :merge, :bin).out.slurp.list, $bytes.list, ':merge';
throws-like { cat(:out).out.slurp }, Exception, message => /'Malformed UTF-8'/, 'text that is no UTF-8';
throws-like { cat(:out, :enc<ascii>).out.slurp }, Exception, message => /ASCII/, '... no ASCII';
throws-like { cat(:out, :enc<nope>) }, X::Encoding::Unknown, 'an encoding that does not exist';

{
    my $out = cat(:out, :enc<latin-1>).out;
    is $out.encoding, 'iso-8859-1', 'the encoding of a pipe';
    is $out.get.ords, (255, 111), 'get in latin-1';
    is $out.lines.map(*.ords).flat, (254, 65), '... and the lines after it';
    nok $out.get.defined, '... and then nothing';
}
is cat(:out, :enc<latin-1>).out.slurp.ords, (255, 111, 10, 254, 10, 65), 'slurp in latin-1';
is shell("cat $file", :out, :enc<latin-1>).out.slurp.chars, 6, '... of a shell';
{
    my $s = cat(:out, :enc<utf8-c8>).out.slurp(:close);
    is $s.lines[0].chars, 2, 'utf8-c8 keeps a byte as a character';
    is cat(:out, :enc<utf8-c8>).out.get.encode('utf8-c8').list, (255, 111), '... and gives it back';
}
is (run 'printf', 'a\0b\0', :out, :enc<utf16le>).out.slurp, 'ab', 'utf16le';
{
    my $out = cat(:out, :bin).out;
    nok $out.encoding.defined, 'a binary pipe has no encoding';
    $out.encoding('latin-1');
    is $out.slurp.ords, (255, 111, 10, 254, 10, 65), '... until it is given one';
}

{
    my $out = cat(:out).out;
    is $out.read(2).list, (255, 111), 'read';
    nok $out.eof, '... is not at the end';
    is $out.read(9).list, (10, 254, 13, 10, 65), '... of more than there is';
    ok $out.eof, '... is at the end';
    is $out.read(3).elems, 0, '... reads nothing there';
}
{
    my $out = (run 'printf', 'ab\ncd ef', :out).out;
    is $out.read(1).list, (97,), 'read before text';
    is $out.get, 'b', 'get after read';
    is $out.getc, 'c', 'getc';
    is $out.readchars(2), 'd ', 'readchars';
    is $out.slurp, 'ef', 'slurp of the rest';
    nok $out.getc.defined, 'getc at the end';
}
is (run 'printf', 'ab\ncd ef', :out).out.words, <ab cd ef>, 'words';
{
    my $out = (run 'printf', 'a\nb\nc\n', :out).out;
    is $out.lines(2), <a b>, 'lines(2)';
    is $out.slurp, "c\n", '... leaves the rest';
}
is (run 'printf', 'a:b:', :out, :nl<:>).out.lines, <a b>, ':nl';
{
    my $out = (run 'printf', 'a\nb\nc', :out, :!chomp).out;
    is $out.get, "a\n", ':!chomp keeps the end of a line';
    is $out.lines, ("b\n", "c"), '... in lines too';
}
is cat(:out, :bin).out.Supply.list.map(*.list).flat, $bytes.list, 'a Supply of bytes';
is cat(:out, :enc<latin-1>).out.Supply.list.join.ords, (255, 111, 10, 254, 10, 65), '... and of text';

{
    my $from = cat(:out, :enc<utf8-c8>);
    is (run 'od', '-An', '-tx1', :in($from.out), :out).out.slurp.words, <ff 6f 0a fe 0d 0a 41>, 'a pipe as :in';
}
{
    my $cat = run 'cat', :in, :out, :bin;
    $cat.in.write(Blob.new(255, 1));
    $cat.in.close;
    is $cat.out.slurp.list, (255, 1), 'written to and read from one child';
    is $cat.exitcode, 0, '... which ends well';
}
{
    my $cat = run 'cat', :in, :out, :enc<latin-1>;
    $cat.in.print("\xff\n\xfe\n");
    $cat.in.close;
    is $cat.out.get.ords, (255,), 'print and get in latin-1';
    is $cat.out.lines.map(*.ords).flat, (254,), '... and the lines after it';
}
{
    my $od = run 'od', '-An', '-tx1', :in, :out, :enc<latin-1>;
    $od.in.print("\xff");
    $od.in.close;
    is $od.out.slurp.trim, 'ff', 'print encodes in the encoding of the pipe';
}
