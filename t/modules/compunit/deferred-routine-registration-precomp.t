use Test;

# ADR-21203: a unit served from the precompilation cache registers its plain
# routines on the first lookup of each name instead of while its mainline
# runs. Calling, taking `&name`, EVAL-ing and redeclaring such a routine must
# behave exactly as with eager registration: compare a cold run, a warm run
# and a warm run with deferral switched off (`MUTSU_EAGER_REGISTRATION=1`).
plan 5;

my $lib = 't/lib';
my $cache = $*TMPDIR.add("mutsu-deferred-registration-{$*PID}");
my $script = $cache.add('probe.raku');

$cache.mkdir;
$script.spurt: qq:to/PROBE/;
    use lib '$lib';
    use DeferredRegistrationProbe;
    sub helper(\$x) \{ "main's helper: \$x" \}
    say uses-helper(3);
    say greets('world');
    say helper-code()(5);
    say helper-code().name;
    say helper-via-eval(7);
    say helper(1);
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
    '7', 'hello, world', '10', 'helper', '14', "main's helper: 1";

my $cold = run-probe();
my $warm = run-probe();
my $eager = run-probe(:MUTSU_EAGER_REGISTRATION<1>);

is $cold, $expected, 'cold run';
is $warm, $expected, 'warm run defers and materializes on use';
is $eager, $expected, 'warm run with eager registration';
is $warm, $eager, 'deferred and eager warm runs agree';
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
