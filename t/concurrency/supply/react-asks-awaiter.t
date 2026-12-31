use Test;

# `react` is `$*AWAITER.await` of an Awaitable that holds its block: an
# awaiter of the program's own decides when, and whether, the block runs.

plan 33;

my @log;
class Asked does Awaiter {
    has &.how;
    method await(Awaitable:D $a) {
        @log.push('asked') if $a.^name.contains('React');
        &!how($a)
    }
    method await-all(Iterable:D $i) { $i.map({ self.await($_) }).list }
}

sub settled($handle) {
    $handle.success ?? $handle.result !! $handle.cause.rethrow
}
# Passes everything on to the built-in awaiter.
my &delegates = { my $*AWAITER := Awaiter::Blocking; await $_ };
# Subscribes to the handle and waits for what it is told.
my &subscribes = -> $a {
    my $handle = $a.get-await-handle;
    if $handle.already { settled($handle) }
    else {
        my $told = Promise.new;
        $handle.subscribe-awaiter(-> $ok, $result {
            $ok ?? $told.keep($result) !! $told.break($result)
        });
        $told.result
    }
};

sub under(&how, &code) {
    @log = ();
    my $died;
    {
        my $*AWAITER = Asked.new(:&how);
        code();
        CATCH { default { $died = $_ } }
    }
    $died
}

for 'delegates', &delegates, 'subscribes', &subscribes -> $name, &how {
    under &how, { react { } };
    is @log, ['asked'], "$name: an empty block";

    under &how, { react { whenever Supply.from-list(1, 2) { @log.push: $_ } } };
    is @log, ['asked', 1, 2], "$name: a list";

    under &how, { react { whenever Promise.in(0.02).then({ 3 }) { @log.push: $_ } } };
    is @log, ['asked', 3], "$name: a promise";

    under &how, {
        react { whenever Supply.interval(0.01) { @log.push: $_; done if $_ == 2 } }
    };
    is @log, ['asked', 0, 1, 2], "$name: `done` in a whenever";

    under &how, { react { whenever Supply.interval(5) { }; done } };
    is @log, ['asked'], "$name: `done` in the block";

    my $sum = 0;
    under &how, { react { whenever Supply.from-list(1, 2, 3) { $sum += $_ } } };
    is $sum, 6, "$name: the block writes to a variable outside";

    under &how, {
        react {
            my $own = 5;
            whenever Supply.from-list(1, 2) { $own++; LAST { @log.push: "last $own" } }
            whenever Promise.in(0.03) { @log.push: $own }
        }
    };
    is @log, ['asked', 'last 7', 7], "$name: the block's own variable is shared";

    my $error = under &how, { react { die 'in the block' } };
    is $error.message, 'in the block', "$name: the block dies";
    ok $error ~~ X::React::Died, '... as X::React::Died';

    $error = under &how, { react { whenever Supply.from-list(1) { die 'in a whenever' } } };
    is $error.message, 'in a whenever', "$name: a whenever dies";
    ok $error ~~ X::React::Died, '... as X::React::Died';
}

under &delegates, {
    react {
        whenever Supply.from-list(1) { @log.push: 'v'; LAST { @log.push: 'last' } }
        CLOSE { @log.push: 'close' }
    }
};
is @log, <asked v last close>, 'the phasers run';

under &delegates, {
    react { whenever Supply.from-list(1) { react { whenever Supply.from-list(5) { @log.push: $_ } } } }
};
is @log, ['asked', 5], 'a react in a whenever asks the awaiter bound there';

sub leaves { react { whenever Supply.from-list(1) { return 9 } }; 1 }
my $left;
under &delegates, { $left = leaves() };
is $left, 9, '`return` in a whenever leaves the routine around the react';

# An awaiter that refuses.
my $error = under { die 'no waiting' }, {
    react { @log.push: 'ran'; whenever Supply.from-list(1) { } }
};
is $error.message, 'no waiting', 'what the awaiter dies of goes on';
ok $error ~~ X::React::Died, '... as X::React::Died';
is @log, ['asked'], '... and the block did not run';

# One that answers without waiting.
{
    my $value;
    under { 42 }, { $value = do react { @log.push: 'ran' } };
    is @log, ['asked'], 'an awaiter that does not wait: the block does not run';
    nok $value.defined, '... and the value of the react is not what it answers';
}

# One that subscribes and goes on.
{
    my $told = Promise.new;
    under -> $a {
        my $handle = $a.get-await-handle;
        $handle.already
            ?? settled($handle)
            !! $a.^name.contains('React')
                ?? $handle.subscribe-awaiter(-> $ok, $ { @log.push: "told $ok"; $told.keep })
                !! subscribes($a);
    }, {
        react {
            whenever Supply.interval(0.05) { @log.push: $_; done if $_ == 1 }
            CLOSE { @log.push: 'close' }
        }
        @log.push: 'on';
    };
    await Promise.anyof($told, Promise.in(10));
    is @log.grep({ $_ ne 'on' }), ['asked', 0, 1, 'close', 'told True'],
        'an awaiter that subscribes and goes on hears of the end later';
    ok @log.first('on', :k) < @log.first('close', :k), '... and the CLOSE phaser waits for it too';
}

@log = ();
react { whenever Supply.from-list(1) { @log.push: $_ } };
is @log, [1], 'no awaiter of its own: nobody is asked';
