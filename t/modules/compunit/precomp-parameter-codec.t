use Test;

# A warm cache read must preserve the parameter expressions decoded from the plan.
plan 4;

my $dir = $*TMPDIR.add("mutsu-native-param-codec-{$*PID}");
$dir.mkdir;
$dir.add('NativeParamProbe.rakumod').spurt: q:to/MODULE/;
    unit module NativeParamProbe;
    sub defaults($value = 3, :$suffix = 'base') is export {
        "$value/$suffix"
    }
    sub bounded($value where * > 0) is export {
        "positive:$value"
    }
    MODULE
$dir.add('probe.raku').spurt: qq:to/SCRIPT/;
    use lib '{$dir.Str}';
    use NativeParamProbe;
    say defaults();
    say defaults(8, :suffix<set>);
    say bounded(5);
    SCRIPT

%*ENV<XDG_CACHE_HOME> = $dir.Str;

sub run-probe() {
    my $proc = run($*EXECUTABLE, $dir.add('probe.raku').Str, :out, :err);
    return %(out => $proc.out.slurp, err => $proc.err.slurp, exit => $proc.exitcode);
}

my %cold = run-probe();
my %warm = run-probe();
is %cold<exit>, 0, 'cold module load succeeds';
is %warm<exit>, 0, 'warm module load succeeds';
is %cold<out>, "3/base\n8/set\npositive:5\n", 'cold signatures keep defaults and constraints';
is %warm<out>, %cold<out>, 'warm signatures match cold signatures';

END {
    try rmtree($dir) if $dir.e;
}

sub rmtree(IO::Path $path) {
    for $path.dir -> $entry {
        $entry.d ?? rmtree($entry) !! $entry.unlink;
    }
    $path.rmdir;
}
