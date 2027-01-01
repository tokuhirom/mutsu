use Test;

# The CLOSE phasers of a `supply` or `react` block run last one first.

plan 10;

my @log;
sub over(Supply $supply) {
    @log = ();
    my $over = Promise.new;
    $supply.tap(done => { $over.keep }, quit => { $over.keep });
    await Promise.anyof($over, Promise.in(10));
    sleep 0.05;
}

over supply {
    whenever Promise.in(0.01) { }
    CLOSE { @log.push: 1 }
    CLOSE { @log.push: 2 }
    CLOSE { @log.push: 3 }
};
is @log, [3, 2, 1], 'a supply that is done';

over supply {
    whenever Promise.in(0.01) { die 'oops' }
    CLOSE { @log.push: 1 }
    CLOSE { @log.push: 2 }
};
is @log, [2, 1], 'a supply that dies';

@log = ();
my $tap = supply {
    whenever Supply.interval(60) { }
    CLOSE { @log.push: 1 }
    CLOSE { @log.push: 2 }
}.tap;
$tap.close;
is @log, [2, 1], 'a tap that is closed';

@log = ();
react {
    CLOSE { @log.push: 1 }
    CLOSE { @log.push: 2 }
    done;
}
is @log.sort, [1, 2], 'a react runs each once';

@log = ();
try react {
    CLOSE { @log.push: 1; die 'in the phaser' }
    CLOSE { @log.push: 2 }
}
is @log, [2, 1], 'a react whose phaser dies';
is $!.message, 'in the phaser', '... dies of that';
ok $! ~~ X::React::Died, '... as X::React::Died';

try react {
    CLOSE { die 'in the phaser' }
    die 'in the block';
}
is $!.message, 'in the phaser', '... also when the block died before';

@log = ();
react {
    CLOSE { @log.push: 1; done }
    CLOSE { @log.push: 2 }
}
is @log, [2, 1], '`done` in a phaser ends that phaser';

try react {
    CLOSE { done }
    CLOSE { done }
}
is $!.message, 'done without supply or react', '... and the block, which can only end once';
