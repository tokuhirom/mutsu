use Test;

# A module's `our &alias = &routine` takes the code object while the routine
# that `routine` calls is still deferred from a warm precompilation cache
# (ADR-21203). Math::Trig does this. Checked against rakudo.
plan 3;

my $lib = $*CWD.add('t/lib').Str;
my $cache = $*TMPDIR.add("mutsu-warm-pending-alias-{$*PID}");
my $script = $cache.add('probe.raku');

$cache.mkdir;
$script.spurt: qq:to/PROBE/;
    use lib '$lib';
    use WarmPendingCodeAlias;
    say same-as-calls-inner(3);
    say calls-inner(4);
    say inner(5);
    PROBE

# Our own cache directory, so the first run really is cold whatever the
# developer's ~/.cache holds.
%*ENV<XDG_CACHE_HOME> = $cache.Str;

sub run-probe() {
    my $proc = run($*EXECUTABLE, $script.Str, :out, :err);
    my $err = $proc.err.slurp;
    my $out = $proc.out.slurp.chomp;
    diag $err if $err;
    $out;
}

my $expected = "7\n9\n10";
is run-probe(), $expected, 'cold run';
is run-probe(), $expected, 'warm run';
is run-probe(), $expected, 'a third run';

END {
    try $cache.&rmtree if $cache.e;
}

sub rmtree(IO::Path $d) {
    for $d.dir -> $e {
        $e.d ?? rmtree($e) !! $e.unlink;
    }
    $d.rmdir;
}
