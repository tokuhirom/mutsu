use Test;

# Line separators, write buffers, encodings and lazy line iterators of file
# handles, and the same of an IO::CatHandle.

plan 34;

my $f = $*TMPDIR.add("mutsu-handle-sep-$*PID.txt");
my $g = $*TMPDIR.add("mutsu-handle-sep-$*PID-2.txt");
END { .unlink if .e for $f, $g }

# --- line separators
$f.spurt("a\r\nb\r\n");
is-deeply $f.open(:nl-in("\n")).lines.List, ("a", "b"), 'a "\n" separator ends a CR-LF line as well';
is-deeply $f.lines(:nl-in("\n")).List, ("a", "b"), 'the same through IO::Path.lines';
{
    my $h = $f.open;
    $h.nl-in = "\n";
    is $h.get, "a", 'the same after an assignment to .nl-in';
    is $h.nl-in, "\n", '.nl-in answers what was assigned';
    $h.nl-in = "";
    is $h.get, "b\n", 'an empty separator never matches';
    $h.close;
}
$f.spurt("a1b2");
is-deeply $f.open(:nl-in("")).lines.List, ("a1b2",), 'only an empty separator: one line';
is-deeply $f.open(:nl-in["", "1"]).lines.List, ("a", "b2"), 'an empty separator among others is dropped';
$f.spurt("one,two three\nfour");
is-deeply $f.open(:nl-in(",")).words.List, ("one,two", "three", "four"), '.words does not split at the separators';

# --- the order of buffered writes
{
    my $h = $f.open(:w, :out-buffer(100));
    $h.print("ab");
    $h.write("cd".encode);
    $h.print("ef");
    is $h.tell, 6, '.tell counts the pending bytes';
    $h.close;
    is $f.slurp, "abcdef", '.write comes after an earlier .print';
}
{
    my $h = $f.open(:w, :out-buffer(100));
    $h.print("abcdef");
    $h.seek(1, SeekFromBeginning);
    $h.print("X");
    $h.close;
    is $f.slurp, "aXcdef", '.seek comes after an earlier .print';
}
{
    my $h = $f.open(:rw, :out-buffer(100));
    $h.seek(0, SeekFromEnd);
    $h.print("gh");
    $h.seek(0, SeekFromBeginning);
    is $h.slurp, "aXcdefgh", 'a read sees the pending bytes';
    $h.close;
}

# --- line iterators read one line at a time
$f.spurt("a\nb\nc\n");
{
    my $h = $f.open;
    my $it = $h.lines.iterator;
    is $it.pull-one, "a", 'the first line';
    is $h.get, "b", 'the handle stands after it';
    is $it.pull-one, "c", 'the iterator goes on from there';
    ok $it.pull-one =:= IterationEnd, 'and ends';
    $h.close;
}
{
    my $h = $f.open;
    my @seen = $h.lines.map({ .uc }).head(1);
    is-deeply @seen, ["A"], 'a mapped line';
    is $h.get, "b", 'the rest is still there';
    $h.close;
}

# --- encodings
$f.spurt(Blob.new(0xE9, 0x61, 0x0A));
is-deeply $f.comb(/\w/, :enc<latin1>).List, ("é", "a"), '.comb(:enc)';
is-deeply $f.split("a", :enc<latin1>).List, ("é", "\n"), '.split(:enc)';
{
    my $h = $f.open(:enc<latin1>);
    is $h.Supply.list.join, "éa\n", '.Supply decodes with the encoding of the handle';
    $h.close;
}
throws-like { $f.slurp }, Exception, message => /'UTF-8'/, 'a decode error is not a failure to open';

# --- IO::CatHandle
$f.spurt("a\r\nb");
$g.spurt("c d,e");
is-deeply IO::CatHandle.new($f, $g, :nl-in("\n")).lines.List, ("a", "b", "c d,e"), 'cat: "\n" ends a CR-LF line';
{
    my $h = IO::CatHandle.new($f, $g);
    $h.nl-in = "\n";
    is $h.get, "a", 'cat: the same after an assignment to .nl-in';
    $h.close;
}
is-deeply IO::CatHandle.new($g, :nl-in(",")).words.List, ("c", "d,e"), 'cat: .words does not split at the separators';
{
    my $switches = 0;
    my $h = IO::CatHandle.new((), :on-switch({ $switches++ }));
    is-deeply $h.get, Nil, 'cat: nothing to read';
    is-deeply $h.get, Nil, 'cat: and still nothing';
    is $switches, 1, 'cat: one switch without sources';
}
{
    my $h = IO::CatHandle.new($f);
    is $h.encoding("latin1"), "iso-8859-1", 'cat: the name of the encoding';
    is $h.encoding, "iso-8859-1", 'cat: which it keeps';
    $h.close;
}
{
    my $h = IO::CatHandle.new((), :bin);
    is-deeply $h.get, Nil, 'cat: .get of an empty binary cat';
    is-deeply $h.words.List, (), 'cat: .words of an empty binary cat';
    is $h.readchars, "", 'cat: .readchars of an empty binary cat';
}
throws-like { my $h = IO::CatHandle.new($f, :bin); LEAVE $h.close; $h.get }, X::IO::BinaryMode, 'cat: .get of a binary cat';
