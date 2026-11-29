use Test;

# `MUTSU_JIT_DUMP` covers loop kernels: with `ops`, a compiled loop kernel
# prints its region's ops and its code address, and the program's output is
# unchanged.

plan 4;

my $file = $*TMPDIR.add("mutsu-jit-dump-loop-kernel-$*PID.raku");
$file.spurt: q:to/CODE/;
    my @data = ^256;
    my $s = 0;
    for ^5000 -> $i { $s += @data[$i +& 255] }
    say $s;
    CODE
LEAVE $file.unlink if $file.e;

my %env = %*ENV;
%env<MUTSU_JIT_DUMP> = 'ops';
%env<MUTSU_JIT_DUMP_FILE>:delete;
my $proc = run($*EXECUTABLE, $file, :out, :err, :%env);
my $out = $proc.out.slurp(:close);
my $err = $proc.err.slurp(:close);

is $proc.exitcode, 0, 'the program runs';
is $out.trim, '629340', 'with its usual output';
like $err, /'mutsu_loop_kernel_' \d+ ' ops['/, 'the loop kernel prints its ops';
like $err, /'mutsu_loop_kernel_' \d+ ' entry at 0x'/, 'and its code address';
