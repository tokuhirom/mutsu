use Test;

# A module's hoisted multi candidates run again at their source positions.
# The second pass still has to publish exports and capture the initialized
# lexical even when it can reuse the exact candidate already in the registry.
plan 18;

my $root = $*TMPDIR.add("mutsu-multi-twin-{$*PID}");
my $lib = $root.add('lib');
$lib.mkdir;
my $module = $lib.add('Twin.rakumod');
$module.spurt: q:to/MODULE/;
    unit module Twin;
    my $answer = 40;
    multi sub choose(Int:D $x) is export { $x + $answer }
    multi sub choose(Str:D $x) is export { $x ~ $answer }
    MODULE

my $script = $root.add('probe.raku');
$script.spurt: qq:to/PROBE/;
    use lib '$lib';
    use Twin;
    say choose(1);
    say choose('x');
    PROBE

%*ENV<XDG_CACHE_HOME> = $root.add('cache').Str;
%*ENV<MUTSU_PRECOMP_TRACE> = '1';

sub probe(*%env) {
    temp %*ENV;
    %*ENV{.key} = .value for %env;
    my $proc = run($*EXECUTABLE, $script.Str, :out, :err);
    %(exit => $proc.exitcode, out => $proc.out.slurp, err => $proc.err.slurp)
}

my %cold = probe();
is %cold<exit>, 0, 'cold module load succeeds';
is %cold<out>, "41\nx40\n", 'cold candidates use the initialized lexical';
is replayed(%cold), 0, 'cold load does not replay a candidate';

my %warm = probe();
is %warm<exit>, 0, 'warm module load succeeds';
is %warm<out>, %cold<out>, 'warm exports and lexical captures match cold';
ok replayed(%warm) > 0, 'warm load replays a static multi candidate';

my %off = probe(MUTSU_PRECOMP_BYTECODE => '0');
is %off<exit>, 0, 'uncached module load succeeds';
is %off<out>, %cold<out>, 'uncached registration agrees with the cached path';

my %disabled = probe(MUTSU_REGISTRATION_REPLAY => '0');
is %disabled<exit>, 0, 'registration replay can be disabled';
is %disabled<out>, %cold<out>, 'disabling replay preserves the result';
is replayed(%disabled), 0, 'the replay switch disables every replay';

$module.spurt: $module.slurp.subst('$answer = 40', '$answer = 41');
my %edited = probe();
is %edited<exit>, 0, 'edited module load succeeds';
is %edited<out>, "42\nx41\n", 'an edited module does not reuse old candidates';
is replayed(%edited), 0, 'source edits invalidate the registration log';

my @logs = find-logs($root.add('cache'));
ok @logs.elems > 0, 'registration sidecars are stored in the private cache';
for @logs -> $log {
    my $bytes = $log.slurp(:bin);
    $bytes[$bytes.elems - 1] +^= 1;
    $log.spurt($bytes);
}
my %damaged = probe();
is %damaged<exit>, 0, 'a damaged registration sidecar is a cache miss';
is %damaged<out>, %edited<out>, 'a damaged sidecar preserves behavior';
is replayed(%damaged), 0, 'a damaged sidecar is not replayed';

sub replayed(%run) {
    %run<err>.lines.grep({ .starts-with('precomp registration: site ') && .contains('replayed') }).elems
}

sub find-logs(IO::Path $d) {
    gather for $d.dir -> $entry {
        if $entry.d { .take for find-logs($entry) }
        elsif $entry.basename.ends-with('.subreg') { take $entry }
    }
}

END {
    try $root.&rmtree if $root.e;
}

sub rmtree(IO::Path $d) {
    for $d.dir -> $e {
        $e.d ?? rmtree($e) !! $e.unlink;
    }
    $d.rmdir;
}
