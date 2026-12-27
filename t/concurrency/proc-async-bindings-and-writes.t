use Test;

# Bound handles, encodings, what the writing methods answer, and the arguments
# the methods of a Proc::Async refuse.

plan 41;

my $dir = $*TMPDIR.add("mutsu-proc-async-{$*PID}");
$dir.mkdir;
END { .unlink for $dir.dir; $dir.rmdir }

sub output(Proc::Async $p, |c) {
    my $out = '';
    $p.stdout(|c).tap({ $out ~= $_ });
    await $p.start;
    $out
}

{
    my $file = $dir.add("out");
    my $fh = $file.open(:w);
    $fh.say("top");
    my $p = Proc::Async.new("printf", 'a\r\n\xff');
    $p.bind-stdout($fh);
    await $p.start;
    $fh.say("end");
    $fh.close;
    is-deeply $file.slurp(:bin).List,
        (|"top\na".encode.list, 13, 10, 255, |"end\n".encode.list),
        'bind-stdout writes the bytes as they are, in order';
}
{
    my $file = $dir.add("both");
    my $fh = $file.open(:w);
    my $p = Proc::Async.new("sh", "-c", "echo a; echo b >&2; echo c");
    $p.bind-stdout($fh);
    $p.bind-stderr($fh);
    await $p.start;
    $fh.close;
    is $file.slurp, "a\nb\nc\n", 'both streams bound to one handle';
}
{
    my $from = Proc::Async.new("printf", '\xff\x01\r\n');
    my $to = Proc::Async.new("od", "-An", "-tx1");
    $to.bind-stdin($from.stdout(:bin));
    my $out = '';
    $to.stdout.tap({ $out ~= $_ });
    my $done = $to.start;
    await $from.start, $done;
    is $out.trim, 'ff 01 0d 0a', 'bind-stdin to the stream of another process';
}
{
    my $run = run("printf", 'x\ny\n', :out);
    my $p = Proc::Async.new("cat");
    $p.bind-stdin($run.out);
    is output($p), "x\ny\n", 'bind-stdin to an IO::Pipe';
}
{
    my $file = $dir.add("in");
    $file.spurt("p\nq\n");
    my $p = Proc::Async.new("cat");
    $p.bind-stdin($file.open);
    is output($p), "p\nq\n", 'bind-stdin to a file';
}

is output(Proc::Async.new("printf", 'a\r\nb')), "a\nb", 'a CR-LF is read as a newline';
is output(Proc::Async.new("printf", 'a\r\nb'), :!translate-nl), "a\r\nb", ':!translate-nl keeps it';
is output(Proc::Async.new("printf", 'a\xe9b'), :enc<latin-1>), "aéb", ':enc of a stream';
is output(Proc::Async.new("printf", 'a\xe9b', :enc<latin-1>)), "aéb", ':enc of the process';
{
    my $p = Proc::Async.new("printf", 'a\xe9b', :enc<latin-1>);
    my $out = '';
    $p.Supply.tap({ $out ~= $_ });
    await $p.start;
    is $out, "aéb", 'and of the merged supply';
}
{
    my $p = Proc::Async.new("sh", "-c", 'echo $0', :arg0<foo>);
    is output($p), "foo\n", ':arg0 is the name the program sees';
    is $p.arg0, 'foo', '.arg0';
    is-deeply Proc::Async.new("true", :win-verbatim-args).win-verbatim-args, True, '.win-verbatim-args';
}

{
    my $p = Proc::Async.new(:w, "cat");
    my $out = '';
    $p.stdout.tap({ $out ~= $_ });
    my $done = $p.start;
    is await($p.print("é\n")), 3, '.print keeps its promise with the bytes written';
    is await($p.say("ab")), 3, '.say';
    is await($p.put(<c d>)), 3, '.put';
    is await($p.write("abc".encode)), 3, '.write';
    is await($p.say([1, 2])), 6, '.say writes the gist';
    $p.close-stdin;
    my $late = $p.print("x");
    try await $late;
    is $late.status, Broken, 'a write after close-stdin breaks its promise';
    like $!.message, /'Cannot write to process'/, 'and says why';
    await $done;
    is $out, "é\nab\ncd\nabc[1 2]\n", 'what the process got';
}
{
    my $p = Proc::Async.new("sleep", "30");
    my $done = $p.start;
    await $p.ready;
    is $p.kill("USR1"), SIGUSR1.value, '.kill answers the signal';
    is (await $done).signal, SIGUSR1.value, 'and sends it';
}
{
    my $p = Proc::Async.new("true");
    throws-like { $p.close-stdin }, X::Proc::Async::OpenForWriting, 'close-stdin without :w';
    throws-like { $p.print("x") }, X::Proc::Async::OpenForWriting, 'print without :w';
}

for (
    'start(1)'           => { .start(1) },
    'stdout(1)'          => { .stdout(1) },
    'kill(1, 2)'         => { .kill(1, 2) },
    'bind-stdin()'       => { .bind-stdin },
    'bind-stdin("x")'    => { .bind-stdin("x") },
    'bind-stdout("x")'   => { .bind-stdout("x") },
    'print()'            => { .print() },
    'write("x")'         => { .write("x") },
    'write of two'       => { .write(Blob.new(1), 2) },
    'ready(1)'           => { .ready(1) },
    'started(1)'         => { .started(1) },
    'command(1)'         => { .command(1) },
) -> (:key($name), :value(&call)) {
    dies-ok { call(Proc::Async.new(:w, "true")) }, "$name is refused";
}

{
    sub pipe() { run("printf", 'a\nb\nc', :out).out }
    is-deeply lines(pipe).List, ('a', 'b', 'c'), 'lines($pipe)';
    is-deeply pipe.lines(:!chomp).List, ("a\n", "b\n", 'c'), '$pipe.lines(:!chomp)';
    is-deeply pipe.lines(2, :!chomp).List, ("a\n", "b\n"), 'with a limit';
    is-deeply words(pipe, 2).List, ('a', 'b'), 'words($pipe, 2)';
}
