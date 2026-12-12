use Test;

# A module's value-position `BEGIN` runs at the module's parse (ADR-21056),
# where `$?DISTRIBUTION` is the module's own distribution, as in the module's
# compile on rakudo: zef's `--version` is `BEGIN $?DISTRIBUTION.meta<version>`.
# It read Nil there, and `mzef --version` printed "unknown". Checked on a cold
# load (the parse runs it) and on a load from the cache (the replay).

plan 2;

my $cache = $*TMPDIR.add("mutsu-dist-begin-value-{$*PID}-{now.Int}");
END { run 'rm', '-rf', ~$cache if $cache.e }

sub run-program() {
    my %env = %*ENV;
    %env<XDG_CACHE_HOME> = ~$cache;
    my $proc = run $*EXECUTABLE, '-I', 't/fixtures/dist-begin-value', '-e',
        'use DistBeginValue; say begin-versions', :out, :err, :%env;
    $proc.out.slurp(:close)
}

is run-program(), "3.1.4 3.1.4\n", 'the parse reads the distribution';
is run-program(), "3.1.4 3.1.4\n", 'a load from the cache keeps the values';
