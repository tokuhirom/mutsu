use Test;

# ADR-21203 slice 3 (§2.4): a program's top-level `use` of a module served
# from the precompilation cache records each deferred family's import as a
# pending alias; the first lookup of the name registers the family and runs
# the import. Calling from a routine, a block, an EVAL, after a later `use`
# and through `&name` must behave exactly as with eager registration: compare
# a cold run, a warm run and a warm run with `MUTSU_EAGER_REGISTRATION=1`.
plan 6;

my $lib = 't/lib';
my $cache = $*TMPDIR.add("mutsu-deferred-import-alias-{$*PID}");
my $script = $cache.add('probe.raku');

$cache.mkdir;
$script.spurt: qq:to/PROBE/;
    use lib '$lib';
    use DeferredMultiProbe;
    sub in-routine(\$x) \{ kind(\$x) \}
    say in-routine(1);
    say in-routine('s');
    \{ say tally(4, 5); \}
    use DeferredRegistrationProbe;
    say uses-inner(2);
    say greets('x');
    say EVAL 'kind(2.5)';
    say &kind.candidates.elems;
    say &never-called.name;
    say MY::<&tally>.name;
    say in-routine(7);
    say ret-typed(3), ' ', &ret-typed.returns.^name;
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
    'Int 1', 'Str s', '2', '102', 'hello, x', 'other', '3', 'never-called',
    'tally', 'Int 7', 'r3 Str:D';

my $cold = run-probe();
my $warm = run-probe();
my $eager = run-probe(:MUTSU_EAGER_REGISTRATION<1>);

is $cold, $expected, 'cold run';
nok $cold.contains('STDERR'), 'cold run is clean';
is $warm, $expected, 'warm run defers the imports and runs them on use';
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
