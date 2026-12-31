use Test;

# `done` in a routine that a `whenever` of a tapped supply block calls ends
# the block, whatever the source of that `whenever` is.

plan 5;

sub finish { done }

sub seen(Supply $supply) {
    my @seen;
    my $over = Promise.new;
    $supply.tap({ @seen.push: $_ }, done => { @seen.push: 'done'; $over.keep }, quit => { @seen.push: 'quit'; $over.keep });
    await Promise.anyof($over, Promise.in(10));
    @seen
}

is seen(supply { whenever Supply.interval(0.01) { emit $_; finish if $_ == 1 } }),
    [0, 1, 'done'], 'an interval';

{
    my $source = Supplier.new;
    start { sleep 0.05; $source.emit($_) for 1..3 };
    is seen(supply { whenever $source.Supply { emit $_; finish if $_ == 2 } }),
        [1, 2, 'done'], 'a supplier';
}

{
    my $source = Supplier.new;
    start { sleep 0.05; $source.emit(1); $source.quit('over') };
    my $supply = supply {
        whenever $source.Supply { emit $_; QUIT { default { finish } } }
        whenever Supply.interval(60) { }
    };
    is seen($supply), [1, 'done'], 'a QUIT phaser';
}

{
    my $source = Supplier.new;
    start { sleep 0.05; $source.emit(1); $source.done };
    my $supply = supply {
        whenever $source.Supply { emit $_; LAST { finish } }
        whenever Supply.interval(60) { }
    };
    is seen($supply), [1, 'done'], 'a LAST phaser';
}

# The body reads its own variable after a `whenever` captured it.
{
    my $supply = supply {
        my $channel = Channel.new;
        whenever $channel { emit $_ }
        $channel.send(1);
        $channel.close;
        for $channel.list { }
    };
    is seen($supply).tail, 'done', 'a variable of the block is the same in and after a whenever';
}
