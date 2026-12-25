use Test;

# The loose operators after `take VALUE` apply to the `take` call, all of them
# in order: only the last operand ran (#24063).
# This file passes under both mutsu and raku.

plan 13;

my @log;
sub note-down($x, $value = True) { @log.push($x); $value }

sub ran(&body, @taken, @logged, Str $what) {
    @log = ();
    my @got = gather body();
    is-deeply @got.List, @taken.List, "$what: taken";
    is-deeply @log.List, @logged.List, "$what: ran";
}

ran { take 1 and note-down(5) and note-down(6) }, (1,), (5, 6), 'and ... and';
ran { take 1 and note-down(5, False) and note-down(6) }, (1,), (5,), 'and stops at a false one';
ran { take 0 or note-down(5, False) or note-down(6) }, (0,), (5, 6), 'or ... or';
ran { take 1 and note-down(5, False) or note-down(6) }, (1,), (5, 6), 'and ... or';
ran { take 1, 2 and note-down(5) }, ((1, 2),), (5,), 'a list';

is-deeply (gather { take 1 and do { take 2 } or take 3 }).List, (1, 2), 'a `take` in the tail';
is-deeply (gather { take 3 andthen take $_ + 1 }).List, (3, 4), 'andthen gets the value';
is-deeply (gather { my $x = 5; take-rw $x and 1 }).List, (5,), 'take-rw takes its value, not the result of `and`';
