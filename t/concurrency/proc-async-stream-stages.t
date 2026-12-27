use Test;

# The output supplies of a Proc::Async under every kind of consumer: stages of
# Supply methods, a react, a promise, a list; and a process that never starts.

plan 41;

sub two-lines() { Proc::Async.new("sh", "-c", "echo a; echo b") }

# What a tap on `&stage` of the lines of a process sees.
sub seen(&stage) {
    my $p = two-lines;
    my @seen;
    stage($p.stdout.lines).tap({ @seen.push($_) });
    await $p.start;
    @seen
}

# The same through a `whenever`.
sub seen-in-react(&stage) {
    my $p = two-lines;
    my @seen;
    react {
        whenever stage($p.stdout.lines) { @seen.push($_) }
        whenever $p.start { }
    }
    @seen
}

for (
    'head'      => (*.head(1),                ['a']),
    'tail'      => (*.tail(1),                ['b']),
    'skip'      => (*.skip(1),                ['b']),
    'reverse'   => (*.reverse,                ['b', 'a']),
    'map'       => (*.map(*.uc),              ['A', 'B']),
    'head, map' => (*.head(1).map(*.uc),      ['A']),
    'map, head' => (*.map(*.uc).head(1),      ['A']),
    'batch'     => (*.batch(:elems(2)),       [('a', 'b'),]),
    'minmax'    => (*.minmax,                 ['a'..'a', 'a'..'b']),
    'zip'       => (*.zip(Supply.from-list(1, 2)), [('a', 1), ('b', 2)]),
) -> (:key($name), :value(($stage, $expected))) {
    is-deeply seen($stage).map(*.item).Array, $expected.map(*.item).Array, "tap: $name";
    is-deeply seen-in-react($stage).map(*.item).Array, $expected.map(*.item).Array, "whenever: $name";
}

{
    my $p = Proc::Async.new("sh", "-c", "echo a; echo b >&2");
    my $all = '';
    react {
        whenever $p.stdout.merge($p.stderr) { $all ~= $_ }
        whenever $p.start { }
    }
    is $all.comb(/\w/).sort.join, 'ab', 'stdout merged with stderr';
}
{
    my $p = two-lines;
    my (@chunks, @last);
    react {
        whenever $p.stdout               { @chunks.push($_) }
        whenever $p.stdout.lines.tail(1) { @last.push($_) }
        whenever $p.start                { }
    }
    is @chunks.join, "a\nb\n", 'a whenever on the stream itself beside one on a stage';
    is-deeply @last, ['b'], 'and the stage';
}
{
    my $p = two-lines;
    my @lines;
    react {
        whenever $p.stdout.lines(:!chomp) { @lines.push($_) }
        whenever $p.start { }
    }
    is-deeply @lines, ["a\n", "b\n"], 'lines(:!chomp) in a whenever';
}
{
    my $p = two-lines;
    my $lines = $p.stdout.lines;
    my $done = $p.start;
    is-deeply $lines.list.List, ('a', 'b'), '.list of a stream';
    await $done;
}
{
    my $p = two-lines;
    my $lines = $p.stdout.lines;
    $p.start;
    is-deeply $lines.Array, ['a', 'b'], '.Array of a stream';
}
{
    my $p = two-lines;
    my $last = $p.stdout.lines.Promise;
    $p.start;
    is await($last), 'b', '.Promise of a stream';
}
{
    my $p = two-lines;
    my $lines = $p.stdout.lines;
    $p.start;
    is $lines.wait, 'b', '.wait of a stream';
}
{
    my $p = two-lines;
    my $done = False;
    $p.stdout.tap(done => { $done = True });
    await $p.start;
    ok $done, 'a tap with nothing but a done handler';
}
{
    my $p = Proc::Async.new("printf", 'a\xff');
    my ($reason, $early);
    $p.stdout.tap({ ; }, quit => { $early = .^name });
    $p.stdout.lines.tap({ ; }, quit => { $reason = .^name });
    await $p.start;
    is $early, 'X::AdHoc', 'malformed bytes quit the first tap';
    is $reason, 'X::AdHoc', 'and the second';
}

# A program that does not exist.
sub missing() { Proc::Async.new("no-such-program-here") }
{
    my $p = missing;
    my %quit;
    $p.stdout.tap({ ; }, quit => { %quit<stdout> = .^name });
    $p.stderr.lines.tap({ ; }, quit => { %quit<stderr> = .^name });
    try await $p.start;
    isa-ok $!, X::OS, 'the start promise breaks with X::OS';
    is %quit<stdout>, 'X::AdHoc', 'the tap on stdout quits';
    is %quit<stderr>, 'X::AdHoc', 'the tap on stderr.lines quits';
}
{
    my $p = missing;
    my $message;
    $p.Supply.tap({ ; }, quit => { $message = .message });
    try await $p.start;
    like $message, /'no-such-program-here'/, 'the tap on the merged supply quits';
}
{
    my $p = missing;
    my $message;
    $p.stdout.map(*.uc).tap({ ; }, quit => { $message = .message });
    try await $p.start;
    like $message, /'no-such-program-here'/, 'a stage passes the quit on';
}
{
    my $p = missing;
    my $promise = $p.stdout.Promise;
    try await $p.start;
    try await $promise;
    is $promise.status, Broken, '.Promise of the stream breaks';
}
{
    my $p = missing;
    my $list = $p.stdout.list;
    try await $p.start;
    dies-ok { $list.elems }, '.list of the stream throws';
}
{
    my $p = missing;
    my $channel = $p.stdout.Channel;
    try await $p.start;
    dies-ok { $channel.receive }, '.Channel of the stream fails';
}
{
    my $p = missing;
    my $stdout = $p.stdout;
    my $start = $p.start;
    my $quit = Promise.new;
    $stdout.tap({ ; }, quit => { $quit.keep(.^name) });
    try await $start;
    is await($quit), 'X::AdHoc', 'a tap made after the start quits too';
}
{
    my $p = missing;
    my @quit;
    react {
        whenever $p.stdout { QUIT { default { @quit.push(.^name) } } }
        whenever $p.start  { QUIT { default { @quit.push(.^name) } } }
    }
    is-deeply @quit.sort.List, ('X::AdHoc', 'X::OS'), 'both whenevers of a react quit';
}
