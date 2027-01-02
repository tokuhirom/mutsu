use Test;

# A `react` inside a `supply` block is a block of its own: a `done` in it ends
# the `react`, and the `supply` goes on; an `emit` in it goes nowhere.

plan 12;

my $never = Supplier.new;
my @log;

sub heard(&make) {
    my $source = Supplier.new;
    @log = ();
    make($source.Supply).tap({ @log.push("e$_") }, done => { @log.push('done') }, quit => { @log.push('quit') });
    $source.emit($_) for 1, 2;
    @log.join(' ')
}

is heard(-> $s {
    supply { whenever $s { react { whenever $never.Supply { }; done }; @log.push("a$_") } }
}), 'a1 a2', 'done in the block of the react';

is heard(-> $s {
    supply { whenever $s { react { whenever Supply.from-list(7, 8) { @log.push($_); done } }; @log.push("a$_") } }
}), '7 a1 7 a2', 'done in a whenever of the react';

is heard(-> $s {
    supply { whenever $s { react { whenever Supply.from-list(7, 8) { if $_ == 7 { done } } }; emit $_ } }
}), 'e1 e2', 'done in a block inside it';

is heard(-> $s {
    supply { react { done }; whenever $s { emit $_ } }
}), 'e1 e2', 'a react in the block of the supply itself';

is heard(-> $s {
    supply { whenever $s { react { CLOSE { @log.push('close') }; done }; @log.push("a$_") } }
}), 'close a1 close a2', 'the CLOSE phaser of the react runs';

is heard(-> $s {
    supply { whenever $s { react { done }; emit $_; done } }
}), 'e1 done', 'done beside the react ends the supply';

{
    my class Asked {
        method await($a) { @log.push('asked'); my $*AWAITER := Awaiter::Blocking; await $a }
    }
    my $*AWAITER = Asked.new;
    is heard(-> $s {
        supply { whenever $s { react { done }; @log.push("a$_") } }
    }), 'asked a1 asked a2', 'the same under an awaiter of the program';
}

# The same when the react is in a routine the block calls.
sub ends-at-once() { react { whenever Supply.from-list(7, 8) { done } } }
is heard(-> $s {
    supply { whenever $s { ends-at-once(); emit $_ } }
}), 'e1 e2', 'done in a react in a routine';

is heard(-> $s {
    supply {
        whenever $s {
            react { whenever (supply { emit 5; emit 6 }) { @log.push($_); done } }
            emit $_
        }
    }
}), '5 e1 5 e2', 'done in a react that reads another supply';

{
    CONTROL { when CX::Warn { @log.push(.message); .resume } }
    my $warning = 'Useless use of emit in react';
    is heard(-> $s {
        supply { whenever $s { react { whenever Supply.from-list(7) { emit $_ } }; emit $_ } }
    }), "$warning e1 $warning e2", 'emit in a react does not reach the supply around it';
    sub emits() { emit 9 }
    is heard(-> $s {
        supply { whenever $s { react { emits() }; emits() } }
    }), "$warning e9 $warning e9", 'nor does the emit of a routine it calls';
    @log = ();
    react { emit 1 }
    is @log.join(' '), $warning, 'emit in a react by itself warns';
}
