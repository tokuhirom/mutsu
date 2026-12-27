use Test;

# A stage (`.map`, `.head`, ...) over a socket's or a timer's Supply taps its
# source once for each tap of its own.

plan 18;

sub ends(Promise $p) { await Promise.anyof($p, Promise.in(20)); $p.status == Kept }

# A connection that sends `$text` and closes.
sub connection(Str $text) {
    my $listener = IO::Socket::Async.listen('127.0.0.1', 0).tap(-> $c {
        $c.print($text).then({ $c.close })
    });
    await IO::Socket::Async.connect('127.0.0.1', await $listener.socket-port)
}

is (await connection('abc').Supply.map(*.uc).reduce(* ~ *).Promise), 'ABC', 'map over a socket';
is (await connection("a\nb\nc\n").Supply.lines.grep(* ne 'b').reduce(* ~ *).Promise), 'ac',
    'stages upon .lines of a socket';
is (await connection('xyz').Supply.produce(* ~ *).tail(1).Promise), 'xyz', 'produce and tail';
is connection('abc').Supply.map(*.uc).list.join, 'ABC', '.list of a stage';
{
    my @got;
    react whenever connection("1\n2\n").Supply.lines.map(+*) { @got.push($_) }
    is-deeply @got, [1, 2], 'a whenever over a stage';
}
{
    # The lines may arrive while the whenever is still being set up.
    my @runs = (^30).map: {
        my @got;
        react whenever connection("1\n2\n").Supply.lines { @got.push($_) }
        @got.join(',')
    };
    is @runs.unique.join('|'), '1,2', 'a whenever misses nothing that arrives early';
}
{
    my $p = connection('z').Supply.Promise;
    ok ends($p), '.Promise of a socket ends with the connection';
    is $p.result, 'z', 'with its last value';
}
ok ends(connection('').Supply.Promise), '.Promise of a socket that sent nothing';
{
    my $c = connection('');
    $c.close;
    ok ends($c.Supply.Promise), 'the Supply of a closed socket is done';
}

my $ticks = Supply.interval(0.005);
is-deeply $ticks.map(* + 10).head(3).list, (10, 11, 12), 'stages over an interval';
is-deeply $ticks.map(* + 10).head(3).list, (10, 11, 12), 'and once more, from the start';
is (await $ticks.grep(* %% 2).head(3).Promise), 4, 'grep and head';
ok ends($ticks.head(0).Promise), 'head(0) ends at once';

# The source may finish before the react subscribes.
{
    my $ended = 0;
    for ^50 {
        react { whenever Supply.interval(0.001).head(1) { LAST $ended++ } }
    }
    is $ended, 50, 'a react sees the end of a source that is quick';
}

{
    my $closed = 0;
    my $stage = $ticks.on-close({ $closed++ }).map(* + 1);
    my $tap = $stage.tap;
    $tap.close;
    ok $closed, '.on-close below a stage runs when its tap closes';
}
{
    my $s = supply { whenever Supply.interval(0.001).head(2) { emit $_ } }
    await $s;
    is $s.^name, 'Supply', 'await leaves the variable it was given alone';
    my $mapped = Supply.interval(0.001).head(2).map(* + 5);
    await $mapped;
    is (await $mapped), 6, 'also for a stage';
}
