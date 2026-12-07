use Test;

plan 8;

my $root = $*TMPDIR.add("mutsu-single-hoist-{$*PID}");
my $lib = $root.add('lib');
$lib.mkdir;
my $module = $lib.add('SingleTwin.rakumod');
$module.spurt: q:to/MODULE/;
    unit module SingleTwin;
    my $offset = 40;
    sub answer($x = 2) is export { $x + $offset }
    MODULE

my $script = $root.add('probe.raku');
$script.spurt: qq:to/PROBE/;
    use lib '$lib';
    use SingleTwin;
    say answer();
    say answer(3);
    PROBE

%*ENV<XDG_CACHE_HOME> = $root.add('cache').Str;

sub probe(*%env) {
    temp %*ENV;
    %*ENV{.key} = .value for %env;
    my $proc = run($*EXECUTABLE, $script.Str, :out, :err);
    %(exit => $proc.exitcode, out => $proc.out.slurp, err => $proc.err.slurp)
}

my %cold = probe();
is %cold<exit>, 0, 'cold module load succeeds';
is %cold<out>, "42\n43\n", 'cold registration retains default and lexical capture';

my %warm = probe();
is %warm<exit>, 0, 'warm module load succeeds';
is %warm<out>, %cold<out>, 'warm registration retains default and lexical capture';

my %off = probe(MUTSU_PRECOMP_BYTECODE => '0');
is %off<exit>, 0, 'uncached module load succeeds';
is %off<out>, %cold<out>, 'uncached registration agrees with warm cache';

$module.spurt: $module.slurp.subst('$offset = 40', '$offset = 41');
my %edited = probe();
is %edited<exit>, 0, 'edited module load succeeds';
is %edited<out>, "43\n44\n", 'edited module installs its new body';

END {
    try $root.&rmtree if $root.e;
}

sub rmtree(IO::Path $d) {
    for $d.dir -> $e {
        $e.d ?? rmtree($e) !! $e.unlink;
    }
    $d.rmdir;
}
