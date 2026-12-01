use Test;

plan 5;

my @one = 1, 2;
my $set = -> $x is rw { $x = 9 };
$set(|@one[0,]);
is-deeply @one, [9, 2], 'a slipped slice passes its element container to an rw parameter';

my @two = 1, 2, 3;
my $set-two = -> $x is rw, $y is rw { $x = 8; $y = 7 };
$set-two(|@two[0, 2]);
is-deeply @two, [8, 2, 7], 'each slipped slice element keeps its own container';

my @deferred = 1, 2;
my $set-with-tail = -> $x is rw, $tail { $x = $tail };
$set-with-tail(|@deferred[0,], @deferred[1] + 5);
is-deeply @deferred, [7, 2], 'a deferred slip keeps the element container';

my @values = 3, 4;
my $read = -> $x { $x + 1 };
is $read(|@values[0,]), 4, 'a readonly parameter still reads the element value';

my @overlap = 1, 2, 3;
@overlap[0..1] = (Nil, |@overlap[0..^1]);
is-deeply @overlap, [Any, 1, 3], 'slice assignment snapshots slipped source cells';
