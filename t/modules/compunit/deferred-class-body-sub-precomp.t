use Test;

# ADR-21203 amendment A2.2: a precompiled unit class body defers its
# `sub` registrations, `is native` ones included. The class's methods
# must still see each routine on every call and through every kind
# of lookup. Compare a cold run, warm runs and a warm run with deferral off
# (`MUTSU_EAGER_REGISTRATION=1`).
plan 5;

my $lib = 't/lib';
my $cache = $*TMPDIR.add("mutsu-deferred-class-sub-{$*PID}");
my $script = $cache.add('probe.raku');

$cache.mkdir;
$script.spurt: qq:to/PROBE/;
    use lib '$lib';
    use DeferredClassSub::Native;
    my \$o = DeferredClassSub::Native.new;
    say \$o.a;
    say \$o.a;
    say \$o.b;
    say \$o.c.raku;
    say exported(), ' ', DeferredClassSub::Native::ours();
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
    '5 42 4',
    '5 42 4',
    '10 11 early',
    '("plain", Bool::False, 5, 6)',
    'exp ours';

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
