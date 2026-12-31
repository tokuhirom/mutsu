use Test;

# Tapping a `Supply.interval` calls `$scheduler.cue(&tick, :every, :in)` and
# keeps what that returns: `cancel` is called on it when the tap is over, however
# it ends. Each tap has a cue, and a count, of its own.

plan 27;

my class Cancel {
    has &.on;
    method cancel() { &!on() }
}

# Runs a tick when it is told to, and records what it is asked for.
my class ManualScheduler {
    has @.log;
    has @.ticks;
    method cue(&code, *%how) {
        my $n = @!ticks.elems;
        @!log.push: "cue $n %how.keys.sort.join(',')";
        @!ticks.push: &code;
        Cancel.new(on => { @!log.push: "cancel $n" })
    }
    method uncaught_handler() { Nil }
    method handle_uncaught($exception) { note $exception }
    method loads() { 0 }
    method tick($n = 0) { @!ticks[$n]() }
}

# The real scheduler, with the cues and the cancellations of intervals counted.
my class CountingScheduler {
    has $.real;
    has $.cues = 0;
    has $.cancels = 0;
    method cue(&code, *%how) {
        my $cancellation = $!real.cue(&code, |%how);
        return $cancellation unless %how<every>;
        $!cues++;
        Cancel.new(on => { $!cancels++; $cancellation.cancel })
    }
    method uncaught_handler() { $!real.uncaught_handler }
    method handle_uncaught($exception) { $!real.handle_uncaught($exception) }
    method loads() { $!real.loads }
}

my $real = $*SCHEDULER;

sub manual(&code) {
    my $scheduler = ManualScheduler.new;
    {
        my $*SCHEDULER = $scheduler;
        code($scheduler);
    }
    $scheduler.log
}

is-deeply manual({ Supply.interval(1).tap({;}).close }), ['cue 0 every,in', 'cancel 0'],
    'closing the tap cancels the cue';

is-deeply manual({ Supply.interval(1).map(* + 1).tap({;}).close }), ['cue 0 every,in', 'cancel 0'],
    'closing the tap of a stage over it does';

{
    my $scheduler = ManualScheduler.new;
    Supply.interval(1, :$scheduler).tap({;}).close;
    is-deeply $scheduler.log, ['cue 0 every,in', 'cancel 0'], 'so with an explicit scheduler';
}

{
    my (@a, @b);
    my $log = manual -> $scheduler {
        my $interval = Supply.interval(1);
        my $first = $interval.tap({ @a.push: $_ });
        my $second = $interval.tap({ @b.push: $_ });
        $scheduler.tick(0);
        $scheduler.tick(0);
        $scheduler.tick(1);
        $second.close;
        $first.close;
    };
    is-deeply @a, [0, 1], 'the first of two taps gets the ticks of its own cue';
    is-deeply @b, [0], 'and so does the second';
    is-deeply $log, ['cue 0 every,in', 'cue 1 every,in', 'cancel 1', 'cancel 0'],
        'each tap cancels its own cue';
}

is-deeply manual({ supply { whenever Supply.interval(1) { emit $_ } }.tap({;}).close }),
    ['cue 0 every,in', 'cancel 0'], 'closing the tap of a supply block cancels';

is-deeply manual({ supply { whenever Supply.interval(1) { done } }.tap({;}); .tick }),
    ['cue 0 every,in', 'cancel 0'], 'so does done in the whenever';

is-deeply manual({ supply { whenever Supply.interval(1) { last } }.tap({;}); .tick }),
    ['cue 0 every,in', 'cancel 0'], 'and last';

is-deeply manual(-> $scheduler {
        supply { whenever Supply.interval(1) { die 'no' } }.tap({;}, quit => { $scheduler.log.push: 'quit' });
        $scheduler.tick;
    }),
    ['cue 0 every,in', 'cancel 0', 'quit'], 'a whenever that dies cancels before the quit';

is-deeply manual(-> $scheduler {
        supply {
            my $tap = do whenever Supply.interval(1) { $tap.close; $scheduler.log.push: 'closed' }
        }.tap({;});
        $scheduler.tick;
    }),
    ['cue 0 every,in', 'cancel 0', 'closed'], 'a whenever that closes its own tap cancels';

{
    my @got;
    my $log = manual -> $scheduler {
        Supply.interval(1).head(2).tap({ @got.push: $_ }, done => { @got.push: 'done' });
        $scheduler.tick for ^2;
    };
    is-deeply @got, [0, 1, 'done'], 'head(2) of an interval gets two ticks';
    is-deeply $log, ['cue 0 every,in', 'cancel 0'], 'and cancels when it has them';
}

throws-like {
        my $scheduler = class { method cue(&code, *%how) { Nil } }.new;
        Supply.interval(1, :$scheduler).tap({;}).close;
    }, X::Method::NotFound, method => 'cancel',
    'a cue that returns no cancellation is reported by the close';

# With a scheduler that passes its work on, on real time.
sub counted(&code) {
    my $scheduler = CountingScheduler.new(:$real);
    my $result;
    {
        my $*SCHEDULER = $scheduler;
        $result = code();
    }
    # The end of an awaited block may reach the scheduler after its result.
    for ^200 { last if $scheduler.cancels; sleep 0.01 }
    ($result, $scheduler.cues, $scheduler.cancels)
}

is-deeply counted({
        my $n = 0;
        react { whenever Supply.interval(0.001) { $n++; done if $_ == 2 } }
        $n
    }), (3, 1, 1), 'a react cues once and cancels at done';

is-deeply counted({
        my $n = 0;
        react { whenever Supply.interval(0.001) { $n++; last if $_ == 2 } }
        $n
    }), (3, 1, 1), 'and at last';

is-deeply counted({
        my @got;
        react {
            whenever Supply.interval(0.001).merge(Supplier.new.Supply) { @got.push: $_; done if $_ == 2 }
        }
        @got
    }), ([0, 1, 2], 1, 1), 'a react on a merge with an interval misses no tick';

is-deeply counted({
        try react { whenever Supply.interval(0.001) { die 'no' } }
        $!.message
    }), ('no', 1, 1), 'and when its body dies';

is-deeply counted({ await supply { whenever Supply.interval(0.001) { emit $_; done if $_ == 2 } } }),
    (2, 1, 1), 'an awaited supply block cancels at done';

is-deeply counted({ await supply { whenever Supply.interval(0.001) { emit $_; last if $_ == 2 } } }),
    (2, 1, 1), 'and at last';

is-deeply counted({
        try await supply { whenever Supply.interval(0.001) { die 'no' } };
        $!.message
    }), ('no', 1, 1), 'and when it dies';

is-deeply counted({ Supply.interval(0.001).head(2).list.List }), ((0, 1), 1, 1), '.list cancels';

# A scheduler that refuses the cue.
{
    my $scheduler = class { method cue(|) { die 'no cue' } }.new;
    throws-like { Supply.interval(1, :$scheduler).tap({;}) }, X::AdHoc, message => 'no cue',
        'a cue that dies is what tap dies of';
    throws-like { react { whenever Supply.interval(1, :$scheduler) { done } } }, X::AdHoc,
        message => 'no cue', 'and what a react dies of';
    throws-like { await supply { whenever Supply.interval(1, :$scheduler) { done } } }, X::AdHoc,
        message => 'no cue', 'and an awaited supply block';
}

# A whenever that closes its own tap closes any source.
{
    my $closed = 0;
    my $supplier = Supplier.new;
    supply {
        my $tap = do whenever $supplier.Supply.on-close({ $closed++ }) { $tap.close }
    }.tap({;});
    $supplier.emit(1);
    is $closed, 1, 'closing the own tap of a whenever closes a live source';
    $supplier.emit(2);
    is $closed, 1, 'once';
}

# vim: expandtab shiftwidth=4
