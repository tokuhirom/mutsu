use Test;

# The output of a child process: kept as bytes, decoded with the pipe's :enc,
# and read through the methods an IO::Handle has.

plan 34;

sub out(*@cmd, *%opts) { run(|@cmd, :out, |%opts).out }

# --- bytes
is-deeply out('printf', '\200\301', :bin).slurp(:close).list, (0x80, 0xC1),
    'a binary pipe keeps bytes that are not UTF-8';
is-deeply out('printf', '\200\301').slurp(:bin).list, (0x80, 0xC1), '.slurp(:bin)';
throws-like { out('printf', '\200').slurp }, Exception, message => /'Malformed UTF-8'/,
    'malformed text dies instead of reading as empty';
throws-like { out('printf', '\200').get }, Exception, message => /'Malformed UTF-8'/, '... in .get';
{
    my $from = run 'printf', '\200\301', :out, :bin;
    my $to = run 'cat', :in($from.out), :out, :bin;
    is-deeply $to.out.slurp(:close).list, (0x80, 0xC1), 'bytes pass from pipe to pipe';
}
{
    my $p = run 'cat', :in, :out, :bin;
    $p.in.write(Buf.new(200, 201));
    $p.in.close;
    is-deeply $p.out.slurp(:close).list, (200, 201), 'bytes written to a child come back';
}
{
    my $p = run 'sh', '-c', 'printf "\200" >&2', :err, :bin;
    is-deeply $p.err.slurp(:close).list, (0x80,), 'the error stream';
}

# --- encodings
is out('printf', '\351 x', :enc<latin1>).slurp, 'é x', ':enc on .slurp';
is-deeply out('printf', '\351 x', :enc<latin1>).words.List, ('é', 'x'), '... on .words';
is out('printf', '\351', :enc<latin1>).encoding, 'iso-8859-1', '.encoding answers it';
is out('printf', 'x').encoding, 'utf8', '... utf8 by default';
nok out('printf', 'x', :bin).encoding.defined, '... and none for a binary pipe';

# --- lines
is-deeply out('printf', 'a\nb\nc').lines(2).List, ('a', 'b'), '.lines with a limit';
{
    my $o = out('printf', 'a\nb\nc');
    $o.lines(1).eager;
    is-deeply $o.lines.List, ('b', 'c'), '... leaves the rest';
}
is-deeply out('printf', 'a\nb').lines(0).List, (), '.lines(0)';
is-deeply out('printf', '\n').lines.List, ('',), 'an empty line is a line';
is-deeply out('printf', 'a\nb', :!chomp).lines.List, ("a\n", 'b'), ':!chomp';
is out('printf', 'a\nb', :!chomp).get, "a\n", '... in .get';
is-deeply out('printf', 'a#b#c', :nl<#>).lines(2).List, ('a', 'b'), ':nl with a limit';

# --- the rest of the IO::Handle readers
is-deeply out('printf', 'a b\nc').words.List, ('a', 'b', 'c'), '.words';
is-deeply out('printf', 'a b\nc').words(2).List, ('a', 'b'), '.words with a limit';
is-deeply out('printf', 'a,b').comb(/\w/).List, ('a', 'b'), '.comb with a regex';
is-deeply out('printf', 'a,b').comb.List, ('a', ',', 'b'), '.comb';
is-deeply out('printf', 'a,b').split(',', :close).List, ('a', 'b'), '.split';
{
    my $o = out('printf', 'abcd');
    is $o.getc, 'a', '.getc';
    is $o.readchars(2), 'bc', '.readchars';
    is $o.slurp, 'd', '... leave the rest';
}
{
    my $o = out('printf', 'abcd');
    is-deeply $o.read(2).list, (97, 98), '.read';
    is $o.slurp, 'cd', '... leaves the rest';
}
{
    my $o = out('printf', 'a');
    ok $o.opened, 'a pipe is open';
    $o.slurp(:close);
    nok $o.opened, '... until a reading :close';
}
{
    my @got;
    out('printf', 'abc').Supply.tap({ @got.push: $_ });
    is @got.join, 'abc', '.Supply';
}

# --- a child that still runs
{
    my $p = run 'cat', :in, :out;
    $p.in.say('a');
    is $p.out.lines(1).List, ('a',), '.lines(1) does not wait for the end of the child';
    $p.in.say('b');
    $p.in.close;
    is-deeply $p.out.lines.List, ('b',), '... and the next read goes on from there';
}
