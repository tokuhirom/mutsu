use Test;

# The parser scans a `use`d module's source for its exports. A scan of a
# `unit module` left that module's name as the importer's unit package, so the
# importer's later statements stood in the scanned module: a top-level `BEGIN`
# after the `use` no longer ran at parse time (#20130). The scan is cached, so
# only a run on a cold cache showed it; this test runs against its own cache
# directory. Checked against rakudo (RakuAST frontend).
plan 3;

my $lib = $*CWD.add('t/lib').Str;
my $cache = $*TMPDIR.add("mutsu-scan-unit-pkg-{$*PID}");
my $script = $cache.add('probe.raku');

$cache.mkdir;
# The syntax error ends the compile: only a `BEGIN` that ran at parse time
# prints.
$script.spurt: qq:to/PROBE/;
    use lib '$lib';
    use WrapMultiCaller;
    BEGIN say 'begin ran';
    my \$x = (;
    PROBE

%*ENV<XDG_CACHE_HOME> = $cache.Str;

sub run-probe() {
    my $proc = run($*EXECUTABLE, $script.Str, :out, :err);
    $proc.err.slurp;
    $proc.out.slurp.chomp;
}

my $cold = run-probe();
my $warm = run-probe();

is $cold, 'begin ran', 'a BEGIN after a scanned unit module runs at parse time';
is $warm, $cold, 'a second run from the scan cache does the same';

# The importer's own package is still the one its statements stand in.
is EVAL(q[use lib 't/lib'; use WrapMultiCaller; class AfterScan { }; AfterScan.^name]),
    'AfterScan', 'a class declared after the use is not put in the scanned module';

END {
    try $cache.&rmtree if $cache.e;
}

sub rmtree(IO::Path $d) {
    for $d.dir -> $e {
        $e.d ?? rmtree($e) !! $e.unlink;
    }
    $d.rmdir;
}
