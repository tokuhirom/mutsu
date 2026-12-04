use Test;

# A Range slice of a built-in positional instance (a `Blob`, a `Buf`) reads
# each index from the `AT-POS` row, as `$b.AT-POS($i)` does, instead of the
# by-name dispatcher once per index (#20195). Every answer is rakudo's;
# checked against it.

plan 9;

my $b = Blob.new(1..5);
is $b[1..2], (2, 3), 'Blob range slice';
is $b[^3], (1, 2, 3), 'an excluding range';
is buf8.new(9, 8, 7)[0..1], (9, 8), 'buf8';
is Buf.new(1, 2)[1..5], (2, 0, 0, 0, 0), 'past the end reads 0';
is blob32.new(1, 2, 3)[1..2], (2, 3), 'blob32';
is 'abc'.encode[0..1], (97, 98), 'utf8';

class V { method AT-POS($i) { $i * 10 } }
is V.new[1..3], (10, 20, 30), 'a user AT-POS still answers its slice';

my $proc = run $*EXECUTABLE, '-e', 'my $b = Blob.new(1..9); my $n = 0; $n += $b[2..5].sum for ^3',
    :err, :out, :env(%*ENV, MUTSU_VM_STATS => 1);
my $err = $proc.err.slurp(:close);
$proc.out.slurp(:close);
ok $err.contains('[mutsu vm-stats]'), 'the stats report ran';
nok $err.contains('/AT-POS='), 'no by-name dispatch site is reached for the slice';
