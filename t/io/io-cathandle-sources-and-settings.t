use Test;

# What an IO::CatHandle takes as a file (paths, strings, any kind of handle,
# in an array or not), and how its settings, `open`, `raku` and callback work.

plan 38;

my $dir = $*TMPDIR.add("mutsu-cathandle-sources-{$*PID}");
$dir.mkdir;
END { with $dir { .unlink for .dir; .rmdir } }
sub made($name, $text) { my $p = $dir.add($name); $p.spurt($text); $p }
my $a = made('a', "a1\na2\n");
my $b = made('b', "b1\nb2");
my $c = made('c', "c1|c2|");

{
    my @files = $a.open, $b, $c.open;
    @files.grep(IO::Handle).elems;
    my $cat = IO::CatHandle.new(@files);
    is-deeply $cat.lines.List, ('a1', 'a2', 'b1', 'b2', 'c1|c2|'), 'handles kept in an array';
}
{
    my @files = ($a, $b, $c)>>.open;
    @files.grep(IO::Handle).elems;
    my $cat = IO::CatHandle.new(@files);
    is-deeply $cat.close, True, 'close is True';
    is-deeply @files.map(*.opened).List, (False, False, False), 'and closes every handle in the array';
}
{
    my $h = $c.open;
    my $in = '|';
    my $cat = IO::CatHandle.new($h, :nl-in($in));
    is-deeply $cat.lines.List, ('c1', 'c2'), 'nl-in from a variable';
    my $list = ['|', '1'];
    is-deeply IO::CatHandle.new($c.open, :nl-in($list)).lines.List, ('c', '', 'c2'), 'nl-in from a list in a variable';
    is-deeply IO::CatHandle.new($c, :nl-in($list)).lines.List, ('c', '', 'c2'), 'the same for a path';
}
{
    my $h = $c.open(:nl-in<|>, :!chomp);
    my $cat = IO::CatHandle.new($h);
    is-deeply $h.chomp, True, 'the handle takes the chomp of the whole';
    is-deeply $cat.lines.List, ('c1|c2|',), 'and its line ends';
}

# Other kinds of handle
{
    is-deeply IO::CatHandle.new(IO::CatHandle.new($a, $b), $c).lines.List,
        ('a1', 'a2', 'b1', 'b2', 'c1|c2|'), 'a cat handle among the files';
    my $inner = IO::CatHandle.new($a, $b);
    my $outer = IO::CatHandle.new($inner, $c);
    is $outer.get, 'a1', 'its first line';
    is $outer.path.basename, 'a', 'and the path of its first file';
    is $outer.slurp, "a2\nb1\nb2c1|c2|", 'slurp reads on to the end';
    is-deeply $inner.opened, False, 'and the inner one is closed after';
}
{
    my $proc = run $*EXECUTABLE, '-e', 'say "x"; say "y"', :out;
    is-deeply IO::CatHandle.new($proc.out, $b).lines.List, ('x', 'y', 'b1', 'b2'), 'the output of a process';
}
{
    my class Loud is IO::Handle { method get { 'loud' } }
    my $cat = IO::CatHandle.new(Loud.new(:path($a)).open, $b);
    is $cat.get, 'loud', "a handle of one's own class answers with its own methods";
    is-deeply IO::CatHandle.new(Loud.new(:path($a)), $b).handles.map(*.^name).List,
        (Loud.^name, 'IO::Handle'), 'and is opened when it is not';
}

# open
{
    my $cat = IO::CatHandle.new($a, $b);
    ok $cat.open === $cat, 'open is the cat handle itself';
    ok $cat.open(:r, :bin) === $cat, 'whatever it is told';
    $cat.slurp;
    ok $cat.open === $cat, 'and after the end';
    my class Own is IO::CatHandle { }
    my $own = Own.new($a);
    ok $own.open === $own, 'also for a subclass';
}

# raku
{
    my $s = "$a";
    my $q = $s.raku;
    is IO::CatHandle.new($s).raku, "IO::CatHandle.new(($q,), :encoding(\"utf8\"))", 'raku';
    is IO::CatHandle.new($s, :bin).raku, "IO::CatHandle.new(($q,), :bin)", 'raku of a binary one';
    is IO::CatHandle.new($s, :!chomp, :nl-in<x>, :encoding<latin1>).raku,
        "IO::CatHandle.new(($q,), :!chomp, :nl-in((\"x\",)), :encoding(\"latin1\"))", 'raku with settings';
    is IO::CatHandle.new($s, :nl-in(['a', 'b']), :on-switch({;})).raku,
        "IO::CatHandle.new(($q,), :nl-in([\"a\", \"b\"]), :encoding(\"utf8\"), :\&.on-switch(\{;}))", 'raku with a callback';
    is IO::CatHandle.new.raku, 'IO::CatHandle.new((), :encoding("utf8"))', 'raku of no files';
    my $back = IO::CatHandle.new($s, "$b", :nl-in<1 2>, :!chomp).raku.EVAL;
    is-deeply $back.lines.List, ('a1', "\na2", "\n", 'b1', "\nb2"), 'raku can be read back';
}

# Settings
throws-like { IO::CatHandle.new($a, :bin, :encoding<utf8>) }, X::IO::BinaryAndEncoding, 'binary with an encoding';
is-deeply IO::CatHandle.new($a).nl-in, ["\n", "\r\n"], 'nl-in is an array';
is-deeply IO::CatHandle.new($a, $b).slurp(:bin).decode, "a1\na2\nb1\nb2", 'slurp(:bin) of a text one';
isa-ok IO::CatHandle.new($a, $b).slurp(:bin), Buf, 'slurp(:bin) is a Buf';

# on-switch
throws-like { IO::CatHandle.new($a, :on-switch(-> $, $, $ { })) }, X::AdHoc,
    message => ':&on-switch must have .count 0, 1, 2, or Inf', 'a callback that takes three';
throws-like { IO::CatHandle.new($a, :on-switch({ die 'no' })) }, X::AdHoc, message => 'no',
    'an error in the callback is thrown by new';
{
    my $n = 0;
    my $cat = IO::CatHandle.new($a, $b, :on-switch({ die 'later' if $n++ }));
    is $cat.get, 'a1', 'the first file is read';
    is $cat.get, 'a2', 'to its end';
    throws-like { $cat.get }, X::AdHoc, message => 'later', 'an error in the callback is thrown by the read';
}

# What a cat handle has no method for
throws-like { IO::CatHandle.new($a).flush }, X::NYI, feature => 'flush', 'flush';
throws-like { IO::CatHandle.new($a).slurp-rest }, X::Obsolete, 'slurp-rest';
throws-like { IO::CatHandle.new($a).out-buffer }, X::NYI, feature => 'out-buffer', 'out-buffer';
