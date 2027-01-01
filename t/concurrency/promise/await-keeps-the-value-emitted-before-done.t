use Test;

# The value a supply block emitted last is what `await` answers, also when the
# body of a `whenever` over another supply block calls `done` right after it.

plan 9;

sub nums { supply { whenever Supply.from-list(1..3) { emit $_ } } }

is await(supply { whenever supply { emit 1; emit 2 } { emit $_; done } }), 1,
    'done after emit, over a block that emits at once';
is await(supply { whenever nums() { emit $_; done if $_ == 2 } }), 2,
    'over a block with a whenever of its own';
is await(supply { whenever nums() { if $_ == 2 { emit $_; done } } }), 2,
    'both in a branch';
is await(supply { whenever supply { emit 1 } { emit $_; emit 9; done } }), 9,
    'the last of two values';
is await(supply {
    whenever supply { whenever supply { emit 1; emit 2 } { emit $_ + 1; done } } {
        emit $_ * 2;
        done
    }
}), 4, 'two blocks that end that way';

{
    my @seen;
    my $got = await supply {
        whenever supply { emit 1; emit 2 } {
            emit $_;
            done;
            LAST { @seen.push: 'LAST' }
        }
        CLOSE { @seen.push: 'CLOSE' }
    };
    is $got, 1, 'with phasers';
    is-deeply @seen, ['CLOSE'], 'done runs CLOSE and no LAST';
}

is await(supply { emit 7; whenever supply { emit 1 } { done } }), 7,
    'a value of the block itself stays';
nok await(supply { whenever supply { emit 1 } { done } }).defined,
    'no value without an emit';
