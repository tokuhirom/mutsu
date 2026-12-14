use Test;

plan 4;

# A supply block's CLOSE phaser runs when the block ends because its live
# inner `whenever`s ended, not only when its body returns with none (#21825).
{
    my $closed = False;
    my @got;
    react {
        whenever supply {
            whenever Supply.interval(0.02).head(2) { emit $_ }
            CLOSE { $closed = True }
        } { @got.push: $_ }
    }
    is-deeply @got, [0, 1], 'the head-limited interval delivers its values';
    ok $closed, 'CLOSE runs once the head-limited interval ends the supply';
}

{
    my $closed = False;
    react {
        whenever supply {
            whenever Supply.interval(0.02) { emit $_; done if $_ == 1 }
            CLOSE { $closed = True }
        } { }
    }
    ok $closed, 'CLOSE runs when a done in the inner whenever ends the supply';
}

{
    my $closed = False;
    react {
        whenever supply {
            whenever Supply.from-list(1, 2) { emit $_ }
            CLOSE { $closed = True }
        } { }
    }
    ok $closed, 'CLOSE still runs after a finite inner whenever';
}
