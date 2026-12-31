use Test;

# `done` in a routine that a `whenever` of a supply block calls ends that block.
# A `react` that reads the block goes on, whatever the block itself reads.

plan 10;

sub read-in-react($s) {
    my @got;
    react {
        whenever $s { @got.push: $_; LAST @got.push: 'L' }
        whenever Promise.in(.2) { @got.push: 'later'; done }
    }
    @got.join(' ')
}

{
    my $n = 0;
    my $s = supply {
        sub fin { done }
        whenever Supply.from-list(1..4) { $n++; .emit; fin if $_ == 3 }
    }
    is read-in-react($s), '1 2 3 L later', 'a list as the source';
    is $n, 3, '... which is read no further';
}

{
    my $s = supply {
        sub fin { done }
        whenever Supply.from-list(1..4) { try { fin if $_ == 3 }; .emit }
    }
    is read-in-react($s), '1 2 L later', '... and the routine called in a `try`';
}

{
    my $s = supply {
        sub fin { done }
        whenever Supply.from-list(1..2) { .emit; LAST { fin } }
    }
    is read-in-react($s), '1 2 L later', '... and the routine called in a LAST phaser';
}

{
    my $n = 0;
    my $s = supply {
        sub fin { done }
        whenever supply { emit $_ for 1..4 } { $n++; .emit; fin if $_ == 3 }
    }
    is read-in-react($s), '1 2 3 L later', 'a supply block as the source';
    is $n, 3, '... which is read no further';
}

{
    my $k = Supplier.new;
    my $closed = 0;
    my $in = supply { whenever $k.Supply { .emit }; CLOSE $closed++ }
    my $s = supply {
        sub fin { done }
        whenever $in { .emit; fin if $_ == 3 }
    }
    start { sleep .05; $k.emit($_) for 1..4; $k.done }
    is read-in-react($s), '1 2 3 L later', 'a supply block that reads a live supply';
    is $closed, 1, '... which is closed once';
}

{
    my $s = supply {
        sub fin { done }
        whenever Supply.from-list(1..4) { .emit; fin if $_ == 3 }
    }
    my $outer = supply { whenever $s { emit $_ * 10; LAST emit 'end' } }
    is read-in-react($outer), '10 20 30 end L later', 'read through another block';
}

{
    my @got;
    react {
        sub fin { done }
        whenever Supply.from-list(1..4) { @got.push: $_; fin if $_ == 3 }
        whenever Promise.in(5) { @got.push: 'late' }
    }
    is @got.join(' '), '1 2 3', 'in a `react` itself it ends the react';
}
