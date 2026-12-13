use Test;

# ADR-21863: a `Channel.Supply` tap drains the backlog (at most what was
# queued when it started) on the tapping thread, and receives every later
# send on the scheduler that was `$*SCHEDULER` when it started.

plan 11;

my $main = $*THREAD.id;
sub where() { $*THREAD.id == $main ?? 'main' !! 'pool' }

{
    my @log;
    my $c = Channel.new;
    $c.send($_) for 1, 2;
    $c.Supply.tap(-> $v { @log.push: "$v\@{ where() }" });
    is-deeply @log, ['1@main', '2@main'], 'the backlog is delivered inside .tap';
    $c.send(3);
    sleep 0.5;
    is @log[2], '3@pool', 'a later send is delivered on the pool';
}

{
    my @log;
    my $c = Channel.new;
    $c.Supply.tap(-> $v { sleep 0.2; @log.push: $v }, done => { @log.push: 'DONE' });
    $c.send(1);
    $c.close;
    is-deeply @log, [], 'send and close return before a slow callback has run';
    sleep 0.8;
    is-deeply @log, [1, 'DONE'], 'the value and then done arrive later';
}

{
    my @log;
    my $c = Channel.new;
    $c.Supply.map({ @log.push: "map\@{ where() }"; $_ }).tap(-> $v { @log.push: "tap\@{ where() }" });
    $c.send(1);
    sleep 0.5;
    is-deeply @log, ['map@pool', 'tap@pool'], 'derived stages run on the worker too';
}

{
    my @log;
    my $c = Channel.new;
    $c.Supply.tap(-> $v { @log.push: $v });
    $c.send($_) for ^30;
    sleep 0.8;
    is-deeply @log, [^30], 'one tap receives the values in queue order';
}

{
    my @log;
    my $c = Channel.new;
    $c.send(1);
    $c.send(2);
    $c.Supply.tap(-> $v { @log.push: $v; $c.send($v * 10) if $v < 10 });
    sleep 0.5;
    # When the values the callback sends arrive is a race in rakudo too; that
    # each arrives once, through its notification, is not.
    is-deeply @log.sort.List, (1, 2, 10, 20), 'values a backlog callback sends arrive once each';
}

{
    my @log;
    my $c = Channel.new;
    my $*SCHEDULER = CurrentThreadScheduler.new;
    $c.Supply.tap(-> $v { @log.push: "A$v" });
    $c.Supply.tap(-> $v { @log.push: "B$v" });
    $c.send($_) for 1..4;
    is-deeply @log, <A1 A2 A3 A4>.Array,
        'under CurrentThreadScheduler each tap polls once per send, in tap order';
}

{
    my @got;
    my $c = Channel.new;
    my $l = Lock.new;
    $c.Supply.tap(-> $v { $l.protect: { @got.push: $v } });
    $c.Supply.tap(-> $v { $l.protect: { @got.push: $v } });
    $c.send($_) for 1..20;
    sleep 0.8;
    is-deeply @got.sort.List, (1..20).List, 'two pool taps share the values, each delivered once';
}

{
    my $reason;
    my $c = Channel.new;
    $c.Supply.tap(-> $ { }, quit => { $reason = $_ });
    $c.fail(X::Str::Numeric.new(source => 'a', pos => 0, reason => 'r'));
    sleep 0.5;
    ok $reason ~~ X::AdHoc && $reason.payload ~~ X::Str::Numeric,
        'a typed failure quits the taps wrapped in X::AdHoc';
}

{
    my @log;
    my $c = Channel.new;
    my $tap = $c.Supply.tap(-> $v { @log.push: $v });
    $tap.close;
    $c.send(7);
    sleep 0.3;
    is $c.poll, 7, 'a closed tap leaves later values in the queue';
}
