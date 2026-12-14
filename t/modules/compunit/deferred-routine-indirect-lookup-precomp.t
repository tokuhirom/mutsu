use Test;

# ADR-21203: a unit served from the precompilation cache registers its plain
# routines on the first lookup of each name. An indirect `&::($name)` is such
# a lookup too: on a warm run it must find the deferred routine, as on a cold
# run (ProcStats' `&::('extract-' ~ $*KERNEL.name)` died "Unkown handler").
plan 4;

my $lib = 't/lib';
my $cache = $*TMPDIR.add("mutsu-deferred-indirect-{$*PID}");
my $script = $cache.add('probe.raku');

$cache.mkdir;
$script.spurt: qq:to/PROBE/;
    use lib '$lib';
    use DeferredIndirectProbe;
    say choose-handler('linux')();
    say choose-handler('other').name;
    PROBE

%*ENV<XDG_CACHE_HOME> = $cache.Str;

sub run-probe(*%env) {
    temp %*ENV;
    %*ENV{.key} = .value for %env;
    my $proc = run($*EXECUTABLE, $script.Str, :out, :err);
    my $err = $proc.err.slurp;
    $proc.out.slurp.chomp ~ ($err ?? "\nSTDERR: $err" !! '');
}

my $expected = "linux handler\nextract-other";

is run-probe(), $expected, 'cold run';
is run-probe(), $expected, 'warm run finds the deferred routine by indirect name';
is run-probe(:MUTSU_EAGER_REGISTRATION<1>), $expected, 'warm run with eager registration';
is run-probe(), $expected, 'a second warm run agrees';

END {
    try $cache.&rmtree if $cache.e;
}

sub rmtree(IO::Path $d) {
    for $d.dir -> $e {
        $e.d ?? rmtree($e) !! $e.unlink;
    }
    $d.rmdir;
}
