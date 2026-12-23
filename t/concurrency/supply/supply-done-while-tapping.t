use Test;

# A producer that finishes on another thread while the tap is still being set up
# must not lose the callbacks registered last. Each round is a new race.

plan 3;

my $rounds = 1500;
my atomicint $closed = 0;
my atomicint $done = 0;
my atomicint $values = 0;

for ^$rounds {
    my $spin = $_ * 2;
    my $supply = Supply.on-demand(
        -> $s { start { my $n = 0; $n++ while $n < $spin; $s.emit(1); $s.done } },
        closing => { $closed⚛++ },
    );
    $supply.tap(-> $ { $values⚛++ }, done => { $done⚛++ });
}

for ^250 {
    last if ⚛$closed == $rounds && ⚛$done == $rounds;
    sleep 0.02;
}

is ⚛$values, $rounds, 'every value arrives once';
is ⚛$done, $rounds, 'every tap sees done once';
is ⚛$closed, $rounds, 'every closing callback runs once';
