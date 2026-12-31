use Test;

# A supply block that ends itself closes the sources its whenevers tapped,
# also those that go on by themselves: an interval, a listening socket.

plan 12;

# Taps the supply, waits for its end, and answers how many values its body saw
# after that.
sub seen-after-end($supply, @seen) {
    my $over = Promise.new;
    $supply.tap({ ; }, done => { $over.keep('done') }, quit => { $over.keep('quit') });
    my $how = await $over;
    my $before = @seen.elems;
    sleep 0.1;
    $how, @seen.elems - $before
}

{
    my @seen;
    my $supply = supply { whenever Supply.interval(0.01) { @seen.push($_); done if $_ == 2 } };
    is-deeply seen-after-end($supply, @seen), ('done', 0), 'done in the body stops an interval';
    is-deeply @seen, [0, 1, 2], 'which has delivered what came before';
}

{
    my @seen;
    my $supply = supply { whenever Supply.interval(0.01) { @seen.push($_); done } };
    is-deeply seen-after-end($supply, @seen), ('done', 0), 'done at the first tick';
    is-deeply @seen, [0], 'one tick';
}

{
    my @seen;
    my $end = Promise.new;
    my $supply = supply {
        whenever Supply.interval(0.01) { @seen.push($_); $end.keep if $_ == 2 }
        whenever $end { done }
    };
    is-deeply seen-after-end($supply, @seen), ('done', 0), 'done in another whenever';
}

{
    my (@first, @second);
    my $supply = supply {
        whenever Supply.interval(0.01) { @first.push($_) }
        whenever Supply.interval(0.01) { @second.push($_); done if $_ == 2 }
    };
    is-deeply seen-after-end($supply, @first), ('done', 0), 'done in one stops the other interval';
}

{
    my @seen;
    my $end = Promise.new;
    my $supply = supply {
        whenever Supply.interval(0.01) { @seen.push($_); $end.keep if $_ == 2 }
        whenever $end { die 'enough' }
    };
    is-deeply seen-after-end($supply, @seen), ('quit', 0), 'a whenever that dies stops the interval';
}

{
    my @seen;
    my $closed = 0;
    my $supply = supply {
        whenever Supply.interval(0.01) { @seen.push($_); done if $_ == 2 }
        CLOSE { $closed++ }
    };
    is-deeply seen-after-end($supply, @seen), ('done', 0), 'a block with a CLOSE phaser';
    is $closed, 1, 'which runs once';
}

{
    my @seen;
    my $tap = supply { whenever Supply.interval(0.01) { @seen.push($_) } }.tap;
    sleep 0.05;
    $tap.close;
    sleep 0.02;
    my $before = @seen.elems;
    sleep 0.1;
    is @seen.elems, $before, 'closing the tap stops the interval';
}

{
    my $end = Promise.new;
    my $over = Promise.new;
    my $port = Promise.new;
    supply {
        my $listener = do whenever IO::Socket::Async.listen('127.0.0.1', 0) -> $conn { $conn.close }
        $listener.socket-port.then({ $port.keep(.result) });
        whenever $end { done }
    }.tap({ ; }, done => { $over.keep });
    my $at = await $port;
    lives-ok { (await IO::Socket::Async.connect('127.0.0.1', $at)).close }, 'the block listens';
    $end.keep;
    await $over;
    dies-ok { (await IO::Socket::Async.connect('127.0.0.1', $at)).close }, 'and no more after its done';
}
