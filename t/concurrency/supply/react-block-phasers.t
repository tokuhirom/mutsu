use Test;

# The block of a `react` runs its own phasers and handlers, and it ends before
# the first event (#23463).

plan 11;

sub log-of(&code) { my @*LOG; code(); @*LOG.join(' ') }
sub note-it($what) { @*LOG.push: $what }

is log-of({ react { LEAVE note-it 'leave'; whenever Supply.from-list(1) { note-it 'event' } } }),
    'leave event', '`LEAVE` runs before the first event';
is log-of({ react { LEAVE note-it 'a'; LEAVE note-it 'b' } }), 'b a', 'several run last first';
is log-of({ react { ENTER note-it 'enter'; LEAVE note-it 'leave'; note-it 'body' } }),
    'enter body leave', 'with `ENTER`';
is log-of({ react { KEEP note-it 'keep'; UNDO note-it 'undo'; note-it 'body'; 1 } }),
    'body keep', '`KEEP`';
is log-of({ react { FIRST note-it 'first'; note-it 'body' } }), 'first body', '`FIRST`';
is log-of({ react { LEAVE note-it 'leave'; done; note-it 'no' } }), 'leave', '`done` in the block';
is log-of({ try react { LEAVE note-it 'leave'; die 'x' } }), 'leave', 'an exception';
is log-of({ react { CATCH { default { note-it 'caught' } }; die 'x' } }), 'caught', '`CATCH`';

sub returns { react { LEAVE note-it 'leave'; return 7 }; 3 }
is log-of({ note-it returns() }), 'leave 7', '`return`';

is log-of({ my $x = 5; react { my $x = 1; LEAVE note-it "leave$x"; whenever Supply.from-list(1, 2) { $x++; note-it $x } }; note-it $x }),
    'leave1 2 3 5', 'the variables of the block';
is log-of({ react { LEAVE note-it 'leave'; whenever Supply.from-list(1, 2, 3) { note-it $_; done if $_ == 2 } } }),
    'leave 1 2', '`done` in a `whenever`';
