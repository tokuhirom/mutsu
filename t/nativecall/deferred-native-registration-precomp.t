use Test;

# ADR-21203 amendment A2.3 (ADR-18012 S2b): a warm load of a precompiled
# module defers the registration of an `is native` declaration, trait
# included, to the first lookup of its name. The BEGIN log that lists such
# declarations is written by the first load that runs the cached mainline, so
# the third run is the first that defers. Every run must print the same thing,
# including with deferral (`MUTSU_EAGER_REGISTRATION=1`) or the log
# (`MUTSU_BEGIN_REPLAY=0`) switched off.
plan 8;

my $lib = 't/lib';
my $cache = $*TMPDIR.add("mutsu-deferred-native-{$*PID}");
my $script = $cache.add('probe.raku');

$cache.mkdir;
$script.spurt: qq:to/PROBE/;
    use lib '$lib';
    use DeferredNativeProbe;
    say uses-strlen('hello');
    say strlen-code().name;
    say &abs.^name.contains('Native');
    say abs(-7);
    say atoi('42');
    say labs(-17);
    say strlen('ab');
    say DeferredNativeProbe::EXPORT::DEFAULT::<&atoi>('5');
    PROBE

%*ENV<XDG_CACHE_HOME> = $cache.Str;

sub run-probe(*%env) {
    temp %*ENV;
    %*ENV{.key} = .value for %env;
    my $proc = run($*EXECUTABLE, $script.Str, :out, :err);
    my $err = $proc.err.slurp;
    $proc.out.slurp.chomp ~ ($err ?? "\nSTDERR: $err" !! '');
}

my $expected = join "\n", '5', 'strlen', 'True', '7', '42', '17', '2', '5';

is run-probe(), $expected, 'cold run';
is run-probe(), $expected, 'first warm run (records the BEGIN log)';
my $traced = run($*EXECUTABLE, $script.Str, :out, :err,
    :env(%*ENV, MUTSU_PRECOMP_TRACE => 1));
my $trace = $traced.err.slurp;
is $traced.out.slurp.chomp, $expected, 'second warm run (defers)';
like $trace, /'log lists 4 deferrable trait(s)'/,
    'the log lists the four is-native declarations';
is run-probe(), $expected, 'a third warm run agrees';
is run-probe(:MUTSU_EAGER_REGISTRATION<1>), $expected, 'warm run with eager registration';
is run-probe(:MUTSU_BEGIN_REPLAY<0>), $expected, 'warm run with the BEGIN log off';
is run-probe(), $expected, 'deferral is back after the switches';

END {
    try $cache.&rmtree if $cache.e;
}

sub rmtree(IO::Path $d) {
    for $d.dir -> $e {
        $e.d ?? rmtree($e) !! $e.unlink;
    }
    $d.rmdir;
}
