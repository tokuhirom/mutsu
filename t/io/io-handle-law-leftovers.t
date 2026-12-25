use Test;

plan 24;

my $dir = $*TMPDIR.add("mutsu-io-law-{$*PID}");
$dir.mkdir;
END { if $dir { .unlink for $dir.dir(test => *.IO.f); try $dir.add("foo").rmdir; try $dir.rmdir } }
my $p = $dir.add("text");

# A limit of zero reads nothing.
$p.spurt("a b\nc\n");
{
    my $h = $p.open;
    is-deeply lines($h, 0).List, (), 'lines($fh, 0)';
    is-deeply lines($h, 1).List, ("a b",), 'and the handle did not move';
    $h.close;
    $h = $p.open;
    is-deeply words($h, 0).List, (), 'words($fh, 0)';
    is-deeply $h.close, True, '.close';
    is-deeply $h.close, True, '.close of a closed handle';
}

# The dot a basename ends with is replaced too.
is "foo.".IO.extension("txt", :parts(0)).Str, "foo.txt", 'extension after a trailing dot';
is "foo..".IO.extension("txt", :parts(0)).Str, "foo..txt", 'only one dot goes';
is "foo.".IO.extension("txt", :parts(0), :joiner("-")).Str, "foo-txt", 'with a joiner';
is "a.b".IO.extension("txt", :parts(0)).Str, "a.b.txt", 'no trailing dot';

# Line reads of UTF-16 files.
for <utf16le utf16be> -> $enc {
    $p.spurt("♥x\nਊy\n\nend", :$enc);
    is-deeply $p.lines(:$enc).List, ("♥x", "ਊy", "", "end"), "lines of $enc";
    is-deeply $p.words(:$enc).List, ("♥x", "ਊy", "end"), "words of $enc";
    my $h = $p.open(:$enc);
    is $h.get, "♥x", ".get of $enc";
    is $h.get, "ਊy", "the next .get of $enc";
    $h.close;
    $h = $p.open(:$enc, :!chomp, :nl-in("y"));
    is $h.get, "♥x\nਊy", ":nl-in and :!chomp of $enc";
    $h.close;
}

# A closed handle takes the encoding of its next .open.
{
    $p.spurt("1foo2");
    my $h = IO::Handle.new(:path($p), :bin).open;
    isa-ok $h.slurp, Buf, 'a binary read';
    $h.close;
    $h.encoding("utf8");
    is-deeply $h.open.slurp, "1foo2", 'a text read after .encoding';
    $h.close;
}

# The test of .dir is asked about each name as it is.
{
    $dir.add("foo").mkdir;
    is-deeply $dir.dir(test => none(".", "..", "text")).map(*.basename).List, ("foo",),
        '.dir with a junction';
    is-deeply $dir.dir(test => any("text", "foo")).map(*.basename).sort.List, ("foo", "text"),
        '.dir with any()';
}

{
    my $proc = run($*EXECUTABLE, "-e", "", :out);
    ok $proc.out.IO === IO::Path, 'a pipe has no path';
    $proc.out.close;
}
