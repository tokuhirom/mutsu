use Test;

# A warm (cache-hit) load defers registering a module's routines until a
# lookup names them. A mainline that reads its routines through `MY::`
# looked them up without that step, which a debug build reports as an
# internal error ("candidate probe ... while its registration is
# deferred") and a release build only survived by chance (#22191).
plan 4;

my $root = $*TMPDIR.add("mutsu-my-stash-warm-{$*PID}");
my $lib = $root.add('lib');
$lib.mkdir;
$lib.add('RepA.rakumod').spurt: q:to/MOD/;
    unit module RepA;
    sub alpha() { 1 }
    my %pad = MY::.grep({ .key.starts-with('&') });
    sub probe() is export { %pad.elems }
    sub has-alpha() is export { %pad<&alpha>() }
    MOD

%*ENV<XDG_CACHE_HOME> = $root.add('cache').Str;

sub run-probe() {
    my $proc = run($*EXECUTABLE, '-I', $lib.Str, '-e',
        'use RepA; say probe(); say has-alpha()', :out, :err);
    ($proc.out.slurp.chomp, $proc.err.slurp.chomp);
}

my ($cold-out, $cold-err) = run-probe();
my ($warm-out, $warm-err) = run-probe();

is $cold-out, "3\n1", 'the cold load reads the routines through MY::';
is $warm-out, "3\n1", 'the warm load reads the same routines';
is $cold-err, '', 'the cold load reports nothing';
is $warm-err, '', 'the warm load reports nothing';

END {
    try $root.&rmtree if $root.e;
}

sub rmtree(IO::Path $d) {
    for $d.dir -> $e {
        $e.d ?? rmtree($e) !! $e.unlink;
    }
    $d.rmdir;
}
