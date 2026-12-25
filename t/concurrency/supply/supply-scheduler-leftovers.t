use Test;

# Leftovers of supplies, schedulers and promises (#23525).
plan 21;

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

# Two taps of one Supplier in a react each get what is emitted after them.
{
    my @got;
    my $s = Supplier.new;
    react {
        whenever $s.Supply { @got.push("a$_") }
        $s.emit("x");
        whenever $s.Supply { @got.push("b$_"); done if $_ eq 'z' }
        $s.emit("y");
        $s.emit("z");
    }
    is @got.join(' '), 'ax ay by az bz', 'two taps in the body';
}
{
    my @got;
    my $s = Supplier.new;
    react {
        whenever Supply.interval(0.01).head(1) {
            whenever $s.Supply { @got.push("a$_") }
            $s.emit("x");
            whenever $s.Supply { @got.push("b$_") }
            $s.emit("y");
            $s.done;
        }
    }
    is @got.join(' '), 'ax ay by', 'two taps in a running whenever';
}
{
    my @got;
    my $s = Supplier.new;
    react {
        whenever Supply.from-list(1, 2) -> $i {
            whenever $s.Supply { @got.push("$i$_") }
            $s.emit("x");
            $s.done if $i == 2;
        }
    }
    is @got.join(' '), '1x 1x 2x', 'a tap for each value of a list';
}

# A react that replays a list waits for what its bodies tapped.
{
    my @got;
    react {
        whenever Supply.from-list(1, 2) -> $i {
            whenever Promise.in(.03) { @got.push($i) }
        }
    }
    is @got.sort.join(' '), '1 2', 'a promise';
}
{
    my @got;
    react {
        whenever Supply.from-list(1) {
            whenever Supply.interval(.01) { @got.push($_); done if $_ == 2 }
        }
    }
    is @got.join(' '), '0 1 2', 'a timer, until done';
}
{
    my @got;
    react {
        whenever supply { emit 1; emit 2 } -> $i {
            whenever Supply.on-demand(-> $s { start { sleep .02; $s.emit($i); $s.done } }) {
                @got.push($_)
            }
        }
    }
    is @got.sort.join(' '), '1 2', 'the values of a supply block';
}
{
    my $died = '';
    react {
        whenever Supply.from-list(1) {
            whenever Supply.on-demand(-> $s { start { sleep .02; $s.quit('gone') } }) {
                QUIT { default { $died = .message } }
            }
        }
    }
    is $died, 'gone', 'a quit reaches the QUIT phaser';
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
