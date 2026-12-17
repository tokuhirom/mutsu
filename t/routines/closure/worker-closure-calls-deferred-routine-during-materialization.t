use Test;

# A closure created on the main thread and run on a worker resolves names
# through the main thread's routine tables. A cache-served module's routines
# are registered on first use, and `CORE::.keys` registers all of them at
# once: the worker must not see the main thread's tables between taking those
# registrations out and replaying them, where `diag`'s private helper
# `_diag` is neither (#22503: "Unknown function: _diag", intermittently).
plan 2;

my $cache = $*TMPDIR.add("mutsu-worker-deferred-routine-{$*PID}");
my $script = $cache.add('probe.raku');

$cache.mkdir;
$script.spurt: q:to/PROBE/;
    use Test;
    my $p = start { diag "from worker" };
    my $n = CORE::.keys.elems;
    await $p;
    say $n > 0 ?? 'ok' !! 'empty';
    PROBE

# Our own cache directory: the first run compiles Test, the later ones load it
# from the cache, which is what defers its routines.
%*ENV<XDG_CACHE_HOME> = $cache.Str;

sub run-probe() {
    my $proc = run($*EXECUTABLE, $script.Str, :out, :err);
    ($proc.out.slurp.chomp, $proc.err.slurp)
}

run-probe();
my @runs = (^8).map({ run-probe() });

is @runs.grep(*[0] eq 'ok').elems, 8, 'every run finishes';
is @runs.grep(*[1].contains('Unknown function')).elems, 0,
    'the worker always finds the deferred routine';

END { run('rm', '-rf', $cache.Str) if $cache.e }
