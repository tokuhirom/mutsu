use Test;

# ADR-21203 amendment A2.1: a precompiled module's own `use` defers its
# imports as a program's top-level `use` does. The importing module's methods
# must still see each imported routine on every call and through every kind
# of lookup. Compare a cold run, warm runs and a warm run with deferral off
# (`MUTSU_EAGER_REGISTRATION=1`).
plan 5;

my $lib = 't/lib';
my $cache = $*TMPDIR.add("mutsu-deferred-nested-import-{$*PID}");
my $script = $cache.add('probe.raku');

$cache.mkdir;
$script.spurt: qq:to/PROBE/;
    use lib '$lib';
    use DeferredNestedImport::Outer;
    use DeferredNestedImport::ChainA;
    use DeferredNestedImport::UserOfOther;
    sub f \{ 'program f' \}
    my \$o = DeferredNestedImport::Outer;
    say \$o.a, ' ', \$o.a, ' ', \$o.b;
    say \$o.reads.raku;
    say \$o.a;
    say DeferredNestedImport::ChainA.via-a;
    say DeferredNestedImport::ChainB.via-b;
    say \$o.callf, ' / ', DeferredNestedImport::UserOfOther.callf, ' / ', f();
    PROBE

%*ENV<XDG_CACHE_HOME> = $cache.Str;

sub run-probe(*%env) {
    temp %*ENV;
    %*ENV{.key} = .value for %env;
    my $proc = run($*EXECUTABLE, $script.Str, :out, :err);
    my $err = $proc.err.slurp;
    $proc.out.slurp.chomp ~ ($err ?? "\nSTDERR: $err" !! '');
}

my $expected = join "\n",
    '2 2 4',
    '("twice", 6, 8, Bool::False, Bool::False, 10)',
    '2',
    'from C then from C',
    'from C',
    'provider f / other f / program f';

is run-probe(), $expected, 'cold run';
is run-probe(), $expected, 'warm run';
is run-probe(), $expected, 'a second warm run';
is run-probe(:MUTSU_EAGER_REGISTRATION<1>), $expected, 'warm run with eager registration';
is run-probe(), $expected, 'deferral is back after the switch';

END {
    try $cache.&rmtree if $cache.e;
}

sub rmtree(IO::Path $d) {
    for $d.dir -> $e {
        $e.d ?? rmtree($e) !! $e.unlink;
    }
    $d.rmdir;
}
