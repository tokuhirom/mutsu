use Test;

# A module's BEGIN-time values hold its mainline scalars' containers
# (ADR-19885), on a cold load and on a load served from the precompilation
# cache alike (#20021): the cached bytecode still runs the module's BEGIN
# prologue in the module's own frame, and BEGIN replay (ADR-18012) never
# records a body whose value holds a container. Only the second run of a
# program sees the cached path, so both runs are pinned here. Checked against
# rakudo: `9,5,7` both times.

plan 2;

my $lib = 't/lib';
my $cache = $*TMPDIR.add("mutsu-begin-container-precomp-{$*PID}");
my $script = $cache.add('probe.raku');

$cache.mkdir;
$script.spurt: qq:to/PROBE/;
    use lib '$lib';
    use PrecompBeginContainer;
    say PrecompBeginContainer::probe();
    PROBE

# Our own cache directory, so the first run really is cold.
%*ENV<XDG_CACHE_HOME> = $cache.Str;

sub run-probe() {
    my $proc = run($*EXECUTABLE, $script.Str, :out, :err);
    $proc.err.slurp;
    $proc.out.slurp.chomp;
}

is run-probe(), '9,5,7', 'a cold load shares the mainline containers';
is run-probe(), '9,5,7', 'a load from the precompilation cache shares them too';

END {
    try $cache.&rmtree if $cache.e;
}

sub rmtree(IO::Path $d) {
    for $d.dir -> $e {
        $e.d ?? rmtree($e) !! $e.unlink;
    }
    $d.rmdir;
}
