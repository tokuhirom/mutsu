use Test;

# A parameter's compiled `where`, default and shape chunks come back from the
# precompilation cache still encoded, and are decoded the first time the binder
# reads them (#19821). Only a warm run takes that path, so run the same program
# twice against a cache directory of its own and compare.
plan 3;

my $lib = 't/lib';
my $cache = $*TMPDIR.add("mutsu-param-chunks-precomp-{$*PID}");
my $script = $cache.add('probe.raku');

$cache.mkdir;
$script.spurt: qq:to/PROBE/;
    use lib '$lib';
    use ParamChunksProbe;
    say probe();
    PROBE

%*ENV<XDG_CACHE_HOME> = $cache.Str;

sub run-probe() {
    my $proc = run($*EXECUTABLE, $script.Str, :out, :err);
    $proc.err.slurp;
    $proc.out.slurp.chomp;
}

my $expected = 'small 5,4:40,6:1,3,small rejected,odd rejected';
my $cold = run-probe();
my $warm = run-probe();

is $cold, $expected, 'cold run binds where clauses, defaults and shapes';
is $warm, $cold, 'warm run from the precompilation cache gives the identical answer';
is $warm, $expected, 'the cached chunks decode on first use';

END {
    try $cache.&rmtree if $cache.e;
}

sub rmtree(IO::Path $d) {
    for $d.dir -> $e {
        $e.d ?? rmtree($e) !! $e.unlink;
    }
    $d.rmdir;
}
