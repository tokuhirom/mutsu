use Test;

# A `whenever` that the body of another one opens keeps the `supply` block it
# is written in going, also while a handler of a block further out is running
# (the shape of a Cro::HTTP router that delegates a request).

plan 5;

sub inner($source, &live) {
    supply whenever $source -> $r { whenever live($r) -> $x { emit $x } }
}

sub outer($requests, &live, &once = -> $r { supply emit $r }) {
    supply whenever $requests -> $r {
        whenever inner(once($r), &live) -> $x { emit $x }
    }
}

{
    my $requests = Supplier.new;
    my $live = Supplier.new;
    my @got;
    outer($requests.Supply, { $live.Supply }).tap({ @got.push($_) });
    $requests.emit(1);
    $live.emit('a');
    $live.emit('b');
    is @got.join(' '), 'a b', 'the inner block waits for its live source';
}

{
    my $requests = Supplier.new;
    my $live = Supplier.new;
    my @got;
    outer($requests.Supply, { $live.Supply }, { Supply.from-list($_) }).tap({ @got.push($_) });
    $requests.emit(1);
    $live.emit('a');
    is @got.join(' '), 'a', 'and when a list of values opened it';
}

{
    my $requests = Supplier.new;
    my $answers = Channel.new;
    outer($requests.Supply, -> $r { start { sleep .01; "answer $r" } }).tap({ $answers.send($_) });
    my @got = (1..3).map: { $requests.emit($_); $answers.receive };
    is @got.join(', '), 'answer 1, answer 2, answer 3', 'a promise as the live source';
}

{
    my $requests = Supplier.new;
    my $live = Supplier.new;
    my @got;
    outer($requests.Supply, { $live.Supply }).tap({ @got.push($_) }, done => { @got.push('done') });
    $requests.emit(1);
    $requests.done;
    $live.emit('a');
    is @got.join(' '), 'a', 'the outer block waits for the inner one';
    $live.done;
    is @got.join(' '), 'a done', 'and ends with it';
}
