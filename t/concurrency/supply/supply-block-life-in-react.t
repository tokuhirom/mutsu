use v6;
use Test;

# A `react` reads a `supply` block whose `whenever`s open further `whenever`s,
# or that reads another `supply` block (#24991): the block goes on until all of
# them are done, its failures are its quit, and its reader's `LAST` and the
# block's `CLOSE` run when it ends, once.

plan 27;

#| What a react over `$supply` sees, as one string.
sub seen(&supply) {
    my @r;
    my $s = supply(@r);
    react {
        whenever $s {
            @r.push: $_;
            LAST { @r.push: 'L' }
            QUIT { default { @r.push: "Q$_" } }
        }
    }
    @r.join('|')
}

sub soon($n = 1) { Promise.in(0.02 * $n) }

# A `whenever` in a `whenever`.
is seen(-> @r { supply { whenever 1..2 { whenever soon() { emit 3 } } } }), '3|3|L', 'in one over a list';
is seen(-> @r { supply { whenever 1..2 { whenever soon() { die 'p' } } } }), 'Qp', '... that dies';
is seen(-> @r { supply { whenever soon() { whenever soon() { emit 3 } } } }), '3|L', 'in one over a promise';
is seen(-> @r { supply { whenever soon() { whenever soon() { die 'p' } } } }), 'Qp', '... that dies';
is seen(-> @r { supply { whenever 1..2 { whenever 1..2 { whenever soon() { emit 5 } } } } }), '5|5|5|5|L', 'three deep';
is seen(-> @r { supply { whenever 1..2 { whenever soon($_) { emit 5; done } } } }), '5|L', '`done` ends the block';
is seen(-> @r { supply { whenever soon() { whenever 1..2 { emit $_ } }; CLOSE { @r.push: 'c' } } }), '1|2|L|c', '`CLOSE` runs at the end';
is seen(-> @r { supply { whenever soon() { whenever Supply.interval(0.01).head(2) { emit $_; LAST { die 'bye' } } } } }),
    '0|1|Qbye', 'a `LAST` that dies';
is seen(-> @r { supply { whenever 1..2 -> $x { whenever supply { emit $x; emit $x + 5 } { emit $_ * 2 } } } }),
    '2|12|4|14|L', 'over a supply block';

# A supply block that reads a supply block.
is seen(-> @r { my $i = supply { whenever soon() { emit 4 } }; supply { whenever $i { emit $_ + 1; LAST { emit 9 } } } }),
    '5|9|L', 'a block over a block';
is seen(-> @r { my $i = supply { whenever 1..2 { whenever soon() { emit 5 } } }; supply { whenever $i { emit $_ + 1; LAST { emit 9 } } } }),
    '6|6|9|L', '... with a nested `whenever`';
is seen(-> @r { my $i = supply { whenever soon() { die 'z' } }; supply { whenever $i { emit $_; QUIT { default { emit "q$_" } } } } }),
    'qz|L', 'the inner quit is handled by the outer block';
is seen(-> @r { my $i = supply { whenever soon() { die 'z' } }; supply { whenever $i { emit $_ } } }),
    'Qz', '... or passed on';
is seen(-> @r { my $i = supply { whenever soon() { emit 1 } }; supply { whenever $i { die 'own'; QUIT { default { @r.push: 'no' } } } } }),
    'Qown', 'a body that dies does not quit its own source';
is seen(-> @r {
        my $i = supply { whenever Supply.interval(0.01) { emit $_ }; CLOSE { @r.push: 'ci' } };
        supply { whenever $i { emit $_; done if $_ == 2 }; CLOSE { @r.push: 'cm' } }
    }), '0|1|2|ci|cm|L', '`done` closes what the block reads';
is seen(-> @r {
        my $i = supply { whenever Supply.interval(0.01) { emit $_ }; CLOSE { @r.push: 'ci' } };
        supply { whenever $i { emit $_; last if $_ == 2; LAST { @r.push: 'li' } }; CLOSE { @r.push: 'cm' } }
    }), '0|1|2|ci|li|cm|L', '`last` ends one `whenever`';

# How a source ends.
is seen(-> @r { supply { whenever Supply.interval(0.01) { emit $_; done; LAST { @r.push: 'no' } }; CLOSE { @r.push: 'c' } } }),
    '0|c|L', '`done` skips the `LAST` of its own `whenever`';
is seen(-> @r { supply { whenever Supply.interval(0.01) { emit $_; last; LAST { @r.push: 'in' } }; CLOSE { @r.push: 'c' } } }),
    '0|in|c|L', '`last` in the only `whenever` ends the block';
is seen(-> @r { supply { emit 1; CLOSE { @r.push: 'c' } } }), '1|L|c', '`CLOSE` comes after the reader\'s `LAST`';

for (
    '1|Qx'       => -> $s { supply { whenever $s { emit $_ } } },
    '1|Ix|L'     => -> $s { supply { whenever $s { emit $_; QUIT { default { emit "I$_" } } } } },
    '1|Qagain x' => -> $s { supply { whenever $s { emit $_; QUIT { default { die "again $_" } } } } },
) -> (:key($expected), :value(&block)) {
    my $s = Supplier::Preserving.new;
    $s.emit(1);
    $s.quit('x');
    is seen(-> @r { block($s.Supply) }), $expected, "a source that quits: $expected";
}

# The reader ends itself.
{
    my @r;
    react {
        whenever supply { for 1..5 { emit $_; @r.push: "after $_" } } {
            @r.push: $_;
            last if $_ == 2;
            LAST { @r.push: 'L' }
        }
    }
    is @r.join('|'), '1|after 1|2|L|after 2', '`last` in the reader leaves the body at its next `emit`';
}
{
    my @r;
    react {
        whenever supply { for 1..3 { emit $_; @r.push: "after $_" } } { next if $_ == 2; @r.push: $_ }
    }
    is @r.join('|'), '1|after 1|after 2|3|after 3', '`next` in the reader is not for the body';
}
{
    my @r;
    react {
        whenever supply { whenever Supply.interval(0.01) { emit $_ }; CLOSE { @r.push: 'c' } } {
            @r.push: $_;
            last if $_ == 2;
            LAST { @r.push: "L$_" }
        }
    }
    is @r.join('|'), '0|1|2|L2|c', '... and ends a live supply block';
}
{
    my $quit;
    try react {
        whenever supply { whenever soon() { emit 1 } } { die 'own'; QUIT { default { $quit = True } } }
    }
    is $!.message ~ ($quit // ''), 'own', 'a reader that dies takes the react with it';
}
is (await supply { whenever soon() { whenever soon() { emit 5; LAST { emit 6 } } } }), 6,
    'an awaited block sees the `LAST` of a nested `whenever`';
