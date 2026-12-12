use Test;

# ADR-21203 slice 2: a unit served from the precompilation cache defers its
# multi candidates and its exported routines too. Dispatch, introspection,
# tagged imports and the export stash must behave exactly as with eager
# registration: compare a cold run, a warm run and a warm run with deferral
# switched off (`MUTSU_EAGER_REGISTRATION=1`).
plan 6;

my $lib = 't/lib';
my $cache = $*TMPDIR.add("mutsu-deferred-multi-registration-{$*PID}");
my $script = $cache.add('probe.raku');

$cache.mkdir;
$script.spurt: qq:to/PROBE/;
    use lib '$lib';
    use DeferredMultiProbe;
    say kind(3);
    say kind('a');
    say kind(1.5);
    say &kind.candidates.elems;
    say tally(1, 2, 3);
    say uses-inner(1), ' ', uses-inner('x');
    say DeferredMultiProbe::EXPORT::DEFAULT::.keys.sort.join(',');
    say DeferredMultiProbe::EXPORT::extra::.keys.sort.join(',');
    say (try ::('&tagged')(1)) // 'not imported';
    \{
        use DeferredMultiProbe :extra;
        say tagged(2), ' ', tagged-multi(3);
    \}
    say ::('&kind')('z');
    say ::('DeferredMultiProbe::EXPORT::DEFAULT').WHO<&tally>.name;
    say &never-called.name;
    PROBE

%*ENV<XDG_CACHE_HOME> = $cache.Str;

sub run-probe(*%env) {
    temp %*ENV;
    %*ENV{.key} = .value for %env;
    my $proc = run($*EXECUTABLE, $script.Str, :out, :err);
    my $err = $proc.err.slurp;
    $proc.out.slurp.chomp ~ ($err ?? "\nSTDERR: $err" !! '');
}

my $cold = run-probe();
my $warm = run-probe();
my $eager = run-probe(:MUTSU_EAGER_REGISTRATION<1>);

ok $cold.starts-with("Int 3\nStr a\nother\n3\n3\n101 sx\n"), 'cold run dispatches';
nok $cold.contains('STDERR'), 'cold run is clean';
is $warm, $cold, 'warm run defers and materializes on use';
is $eager, $cold, 'warm run with eager registration';
is $warm, $eager, 'deferred and eager warm runs agree';
is run-probe(), $cold, 'a second warm run agrees';

END {
    try $cache.&rmtree if $cache.e;
}

sub rmtree(IO::Path $d) {
    for $d.dir -> $e {
        $e.d ?? rmtree($e) !! $e.unlink;
    }
    $d.rmdir;
}
