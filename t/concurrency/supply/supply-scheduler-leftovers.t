use Test;

# Leftovers of supplies, schedulers and promises (#23525).
plan 14;

# A `whenever` on an on-demand supply whose producer emits from another thread
# is served to its end, and closed once, when it is tapped inside another
# `whenever`.
{
    my atomicint $closed = 0;
    my $source = Supply.on-demand:
        -> $s { start { $s.emit(42); $s.done } },
        closing => { $closed⚛++ };
    my $got = Channel.new;
    react {
        whenever Supply.from-list(^40) {
            whenever $source { $got.send($_) }
        }
    }
    $got.close;
    is $got.list.elems, 40, 'a nested whenever gets every value';
    is $closed, 40, 'and closes each supply once';
}
{
    my $source = Supply.on-demand: -> $s { start { sleep .05; $s.emit(1); $s.done } };
    my $seen = Channel.new;
    react {
        for ^4 {
            whenever $source {
                $seen.send('v');
                LAST { $seen.send('L') }
            }
        }
    }
    $seen.close;
    is $seen.list.sort.join, 'LLLLvvvv', 'LAST runs once for each';
}

# Each CurrentThreadScheduler has its own handler and no load.
{
    my @log;
    my $a = CurrentThreadScheduler.new;
    my $b = CurrentThreadScheduler.new;
    $a.uncaught_handler = -> $e { @log.push: "a {$e.message}" };
    nok $b.uncaught_handler.defined, 'a handler belongs to one scheduler';
    nok $*SCHEDULER.uncaught_handler.defined, 'not to the default one';
    $b.uncaught_handler = -> $e { @log.push: "b {$e.message}" };
    $a.cue({ die 1 });
    $b.cue({ die 2 });
    is @log, ['a 1', 'b 2'], 'each runs its own';
    my $later = $*SCHEDULER.cue({ ; }, :in(100));
    is CurrentThreadScheduler.new.loads, 0, 'loads is 0 beside a cued job';
    $later.cancel;
}

# `Supply.grab` hands over all values at once.
is Supply.from-list(3, 1, 2).grab(*.sort).list, (1, 2, 3), 'grab';

# A channel read into an array literal.
{
    my $c = Channel.new;
    $c.send($_) for ^3;
    $c.close;
    is-deeply [$c.list], [0, 1, 2], '[$channel.list]';
}

# What a promise is broken with is its cause.
{
    my $p = Promise.new;
    $p.break('why');
    is $p.cause.message, 'why', 'a string becomes the message of the cause';
    is $p.cause.payload, 'why', 'and its payload';
}
{
    my $p = Promise.new;
    my $v = $p.vow;
    $v.keep(5);
    is $p.result, 5, 'a vow keeps its promise';
    throws-like { $v.keep(6) }, X::Promise::Resolved, 'only once';
}

# The range `minmax` answers has values for endpoints.
{
    my @a = -5;
    my $bound := @a[0];
    my @got;
    Supply.from-list(@a).minmax.tap({ @got.push: $_ });
    ok @got[0] eqv (-5 .. -5), 'minmax of an element something else holds';
}
