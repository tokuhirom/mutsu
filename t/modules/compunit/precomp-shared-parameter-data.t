use Test;

# Registration shares the signature data with the routine body. Exercise both
# the cold codec write and a warm cache read, including a named parameter and
# two multi candidates whose signatures must remain distinct.
plan 5;

my $dir = $*TMPDIR.add("mutsu-shared-params-{$*PID}");
$dir.mkdir;
$dir.add('SharedParamProbe.rakumod').spurt: q:to/MODULE/;
    unit module SharedParamProbe;
    sub named($value, :$suffix = 'plain') is export { "$value/$suffix" }
    multi sub picked(Int $value) is export { "int:$value" }
    multi sub picked(Str $value) is export { "str:$value" }
    MODULE
$dir.add('probe.raku').spurt: qq:to/SCRIPT/;
    use lib '{$dir.Str}';
    use SharedParamProbe;
    say named(7);
    say named(8, :suffix<set>);
    say picked(9);
    say picked('x');
    SCRIPT

%*ENV<XDG_CACHE_HOME> = $dir.Str;

sub run-probe() {
    my $proc = run($*EXECUTABLE, $dir.add('probe.raku').Str, :out, :err);
    return %(out => $proc.out.slurp, err => $proc.err.slurp, exit => $proc.exitcode);
}

my %cold = run-probe();
my %warm = run-probe();
is %cold<exit>, 0, 'cold module registration succeeds';
is %warm<exit>, 0, 'warm module registration succeeds';
is %cold<out>, "7/plain\n8/set\nint:9\nstr:x\n", 'cold signatures dispatch correctly';
is %warm<out>, %cold<out>, 'warm signatures match cold signatures';
is %warm<err>, %cold<err>, 'warm registration adds no diagnostic';

END {
    try rmtree($dir) if $dir.e;
}

sub rmtree(IO::Path $path) {
    for $path.dir -> $entry {
        $entry.d ?? rmtree($entry) !! $entry.unlink;
    }
    $path.rmdir;
}
