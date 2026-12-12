use Test;

# `nqp::p6staticouter` reads each chunk's static descriptor chain (ADR-21159),
# which the precompilation codec stores with the chunk. A module restored from
# the cache must answer the same chain as a freshly compiled one -- only the
# second run sees the restored chunks, so run the probe twice against our own
# cache directory.
plan 3;

my $lib = 't/lib';
my $cache = $*TMPDIR.add("mutsu-static-outer-precomp-{$*PID}");
my $script = $cache.add('probe.raku');

$cache.mkdir;
$script.spurt: qq:to/PROBE/;
    use lib '$lib';
    use StaticOuterProbe;
    say static-outer-probe();
    PROBE

%*ENV<XDG_CACHE_HOME> = $cache.Str;

sub run-probe() {
    my $proc = run($*EXECUTABLE, $script.Str, :out, :err);
    $proc.err.slurp;
    $proc.out.slurp.chomp;
}

my $cold = run-probe();
my $warm = run-probe();

is $cold, 'inner-routine,outer-routine,<unit>',
    'cold run: the nested routine, its enclosing routine, the module unit';
is $warm, $cold, 'warm run from the precompilation cache gives the same chain';
ok $warm.ends-with('<unit>'), 'the restored chain still reaches the unit';

END {
    try $cache.&rmtree if $cache.e;
}

sub rmtree(IO::Path $d) {
    for $d.dir -> $e {
        $e.d ?? rmtree($e) !! $e.unlink;
    }
    $d.rmdir;
}
