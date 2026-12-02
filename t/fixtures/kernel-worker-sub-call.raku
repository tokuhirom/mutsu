# A counted loop calling a unit sub, run on a worker thread: from a `start`
# block, from `Thread.start` with a block and with `&work` itself (#19919).
# Each prints its result; the caller compares them and reads the
# `MUTSU_VM_STATS` loop-kernel line.
sub inc($x) { $x + 1 }
sub work { my $s = 0; for ^20_000 { $s = inc($s) }; $s }

say 'start=', await start { work() };
my $r;
Thread.start({ $r = work() }).finish;
say 'thread-block=', $r;
my $t = Thread.start(&work);
$t.finish;
say 'main=', work();
