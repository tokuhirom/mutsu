use Test;

# `done` in a routine that a `whenever` calls ends the `supply` block around
# the routine, for whoever waits for the block (#25913).

plan 15;


# The value of $supply after `await`, or a note when that does not end.
sub awaited($supply, &feed) {
    my $answer = $supply.Promise;
    feed();
    await Promise.anyof($answer, Promise.in(10));
    $answer.status eq 'Kept' ?? $answer.result !! "not kept: $answer.status()";
}

{
    my $in = Supplier.new;
    my $s = supply {
        sub finish { done }
        whenever $in.Supply { .emit; finish }
    }
    is awaited($s, { $in.emit: 5; $in.emit: 6 }), 5, 'a Supplier';
}

{
    my $in = Supplier.new;
    my $s = supply {
        my &finish = { done };
        whenever $in.Supply { .emit; finish() if $_ == 6 }
    }
    is awaited($s, { $in.emit: $_ for 5, 6, 7 }), 6, 'a block in a variable';
}

{
    my $in = Channel.new;
    my $s = supply {
        sub finish { done }
        whenever $in { .emit; finish }
    }
    is awaited($s, { $in.send: 5 }), 5, 'a Channel';
}

{
    my $in = Supplier.new;
    my $s = supply {
        sub finish { done }
        whenever $in.Supply { .emit; LAST finish }
        whenever Supplier.new.Supply { }
    }
    is awaited($s, { $in.emit: 5; $in.done }), 5, 'in a LAST phaser';
}

{
    my $in = Supplier.new;
    my $s = supply {
        sub finish { done }
        whenever $in.Supply { .emit; QUIT { default { finish } } }
        whenever Supplier.new.Supply { }
    }
    is awaited($s, { $in.emit: 5; $in.quit: 'x' }), 5, 'in a QUIT phaser';
}

{
    my $in = Supplier.new;
    my $other = Supplier.new;
    my $s = supply {
        my $open = 2;
        sub finish { done if --$open == 0 }
        whenever $in.Supply { .emit; LAST finish }
        whenever $other.Supply { .emit; LAST finish }
        whenever Supplier.new.Supply { }
    }
    is awaited($s, { $in.emit: 1; $in.done; $other.emit: 2; $other.done }), 2,
        'shared by two sources';
}

{
    my $in = Supplier.new;
    my @seen;
    my $s = supply {
        sub finish { done }
        CLOSE @seen.push: 'closed';
        whenever $in.Supply { @seen.push: $_; finish }
    }
    is-deeply awaited($s, { $in.emit: 5; $in.emit: 6 }), Nil, 'nothing emitted';
    is-deeply @seen, [5, 'closed'], 'the block is closed, once';
}

# What the block does in a `react` or in another block, which go on.
sub in-react($supply, &feed) {
    my @seen;
    my $stop = Promise.new;
    react {
        whenever $supply {
            @seen.push: $_;
            LAST { @seen.push: 'end'; $stop.keep }
        }
        whenever $stop { @seen.push: 'later'; done }
        whenever Promise.in(10) { @seen.push: 'timeout'; done }
        feed();
    }
    @seen.join: ' ';
}

{
    my $in = Supplier.new;
    my $s = supply {
        sub finish { done }
        whenever $in.Supply { .emit; finish }
    }
    is in-react($s, { start { sleep .1; $in.emit: 5; $in.emit: 6 } }), '5 end later',
        'the react around it goes on';
}

{
    my $in = Channel.new;
    my $s = supply {
        sub finish { done }
        whenever $in { .emit; finish }
    }
    is in-react($s, { $in.send: 5; $in.send: 6 }), '5 end later', '... with a Channel';
}

{
    my $s = supply {
        sub finish { done }
        whenever Supply.interval(.01) { .emit; finish if $_ == 1 }
    }
    is in-react($s, {;}), '0 1 end later', '... with an interval';
}

{
    my $in = Supplier.new;
    my $s = supply {
        sub finish { done }
        whenever $in.Supply { .emit; LAST finish }
        whenever Supplier.new.Supply { }
    }
    is in-react($s, { start { sleep .1; $in.emit: 5; $in.done } }), '5 end later',
        '... from a LAST phaser';
}

{
    my $in = Supplier.new;
    my $s = supply {
        sub finish { done }
        whenever $in.Supply { .emit; QUIT { default { finish } } }
        whenever Supplier.new.Supply { }
    }
    is in-react($s, { start { sleep .1; $in.emit: 5; $in.quit: 'x' } }), '5 end later',
        '... from a QUIT phaser';
}

{
    my $in = Supplier.new;
    my $stop = Promise.new;
    my $inner = supply {
        sub finish { done }
        whenever $in.Supply { .emit; finish }
    }
    my $outer = supply {
        whenever $inner { emit $_ * 2; LAST $stop.keep }
        whenever $stop { emit 'later'; done }
    }
    is awaited($outer, { $in.emit: 5 }), 'later', 'the supply around it goes on';
}

{
    my $in = Supplier.new;
    my $s = supply {
        whenever $in.Supply { .emit; done }
    }
    is awaited($s, { $in.emit: 5; $in.emit: 6 }), 5, 'done in the whenever itself';
}
