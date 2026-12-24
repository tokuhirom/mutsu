use Test;

# A statement modifier adds no scope: `say $OUTER::d if 1` looks from the
# enclosing block, and `{ ... } if 1` has just the block's own scope (#23597).

plan 16;

my $d = 3;
my $out;

sub last-if { my $d = 4; $out = $OUTER::d if 1 }
last-if; is $out, 3, 'the last statement of a routine, if';
sub last-unless { my $d = 4; $OUTER::d unless 0 }
is last-unless, 3, 'the last statement of a routine, unless';
is-deeply (do { my $d = 4; my @r; @r.push: $OUTER::d with 1; @r }), [3], 'with';

sub note-to(&code) { $out = Nil; code(); $out }

is note-to({ my $d = 4; { $out = $OUTER::d } if 1; 1 }), 4, 'a block with if';
is note-to({ my $d = 4; { $out = $OUTER::d } unless 0; 1 }), 4, 'a block with unless';
is note-to({ my $d = 4; { $out = $OUTER::d } for 1; 1 }), 4, 'a block with for';
is note-to({ my $d = 4; { $out = $OUTER::d } with 1; 1 }), 4, 'a block with with';
is note-to({ my $d = 4; { $out = $OUTER::d } given 1; 1 }), 4, 'a block with given';
is note-to({ my $d = 4; my $i = 0; { $out = $OUTER::d; $i++ } while $i < 1; 1 }), 4,
    'a block with while';
is note-to({ my $d = 4; { my $d = 5; $out = $OUTER::d } if 1; 1 }), 4,
    'a block with a variable of its own';
is (do { my $d = 4; { $OUTER::d = 5 } if 1; $d }), 5, 'an assignment from the block';

# What the modified block does otherwise is unchanged.
my @log;
sub leaving { { LEAVE @log.push: 'left'; 7 } if 1 }
is leaving, 7, 'a last block with a LEAVE answers its value';
is-deeply @log, ['left'], 'and runs the LEAVE';
sub counting { { state $n = 0; ++$n } if 1 }
is-deeply (counting, counting), (1, 1), 'its state starts anew on every run';
sub taking { { $^x + 1 } if 4 }
is taking, 5, 'its placeholder is the condition';
is ({ $^x + 1 } if 4), 5, 'in parentheses too';
