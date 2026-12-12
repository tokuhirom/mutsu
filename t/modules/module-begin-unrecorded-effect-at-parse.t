use Test;

# A module BEGIN whose effect the precompilation entry cannot record (here,
# anything beyond plain assignments to the module's variables) runs at the
# module's parse too (ADR-21056 amendment A2). A load from the cached tree runs
# it again in the module's prologue (ADR-18012 §2.3, per BEGIN), so every load
# sees its effect. A replay-safe BEGIN beside it runs only at the compile.
# The load that parsed caches no bytecode. The next load compiles the cached
# tree and caches that, and later loads are bytecode hits.

plan 9;

my $cache = $*TMPDIR.add("mutsu-module-begin-unrecorded-{$*PID}-{now.Int}");
END { run 'rm', '-rf', ~$cache if $cache.e }

sub run-program(Str $code) {
    my %env = %*ENV;
    %env<XDG_CACHE_HOME> = ~$cache;
    my $proc = run $*EXECUTABLE, '-I', 't/lib/ModuleBeginReplayUnsafe', '-e', $code,
        :out, :err, :%env;
    ($proc.out.slurp(:close), $proc.err.slurp(:close).lines.grep(/begin/).join(','))
}

my $top = 'use MBRUTop; say mbru-top';
my ($out, $err) = run-program($top);
is $out, "V5\n", 'the parse that compiles the module leaves both effects';
is $err, 'MBRUTop begin,MBRUTop begin2', 'both BEGINs ran once, at the parse';
($out, $err) = run-program($top);
is $out, "V5\n", 'a load from the cached tree keeps both effects';
is $err, 'MBRUTop begin', 'it runs only the BEGIN whose effect is not recorded';
($out, $err) = run-program($top);
is $out, "V5\n", 'so does a bytecode hit';
is $err, 'MBRUTop begin', 'which runs the same BEGIN again';

my $nested = 'use MBRUNested; say mbru-nested';
($out, $err) = run-program($nested);
is $out, "A\n", 'a nested one leaves its effect at the parse';
($out, $err) = run-program($nested);
is $out, "A\n", 'and on a load from the cached tree';
($out, $err) = run-program($nested);
is "$out|$err", "A\n|MBRUNested begin", 'and on a bytecode hit, running once';
