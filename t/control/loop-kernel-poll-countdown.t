use Test;

# A loop kernel keeps its poll countdown in a register for the run; it must
# still reach a safepoint every few thousand iterations, so a worker thread
# that needs the collector (or the interpreter) finishes while the main
# thread spins in a long kernel loop.

plan 3;

my $p = start {
    my @a;
    for ^20000 { @a.push: [$_, $_ * 2] }
    @a.elems;
};
my $t = 0;
for 1 .. 3_000_000 { $t += $_ }
is $t, 4500001500000, 'the kernel loop sums correctly';
is await($p), 20000, 'a worker allocating during the loop finishes';

my $n = 0;
for 1 .. 10 { for 1 .. 5000 { $n += 1 } }
is $n, 50000, 'nested kernel loops count every iteration';
