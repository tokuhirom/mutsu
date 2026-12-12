use Test;

# A module unit's top-level BEGIN runs at the module's parse (ADR-21056 M1).
# It runs once, when the module is compiled: a load from the precompilation
# cache replays the state it left and runs no BEGIN code, as on rakudo. (State
# mutsu's cache cannot hold yet, a closure, makes every load compile the
# module, so the BEGIN runs at each of those parses: never fewer times than it
# must, though more than on rakudo.)

plan 7;

my $cache = $*TMPDIR.add("mutsu-module-begin-{$*PID}-{now.Int}");
END { run 'rm', '-rf', ~$cache if $cache.e }

sub run-program(Str $code) {
    my %env = %*ENV;
    %env<XDG_CACHE_HOME> = ~$cache;
    my $proc = run $*EXECUTABLE, '-I', 't/lib/ModuleBeginAtParse', '-e', $code,
        :out, :err, :%env;
    ($proc.out.slurp(:close), $proc.err.slurp(:close).lines.grep(/begin/).join(','))
}

my ($out, $err) = run-program('use MBAPValue; say mbap-value');
is $out, "42\n", 'the value a module BEGIN left is the variable\'s';
is $err, 'MBAPValue begin', 'the BEGIN ran at the compile';
($out, $err) = run-program('use MBAPValue; say mbap-value');
is $out, "42\n", 'a cached load keeps the value';
is $err, '', 'a cached load runs no BEGIN';

($out, $err) = run-program('use MBAPClosure; say mbap-closure');
($out, $err) = run-program('use MBAPClosure; say mbap-closure');
is $out, "7\n", 'a closure a module BEGIN left works on a later load';

($out, $err) = run-program('use MBAPNested; say mbap-nested');
is $out, "5\n", 'a module BEGIN in a routine still gives its value';

# A module compiled by a run-time `require` runs its BEGIN inside the frame
# that requires it, which keeps its own variables.
($out, $err) = run-program(
    'sub f { my $a = 1; my $b = 2; require MBAPRequired; $a + $b ~ MBAPRequired::mbap-required() }; say f()');
is $out, "3required\n", 'a run-time require of a module with a BEGIN leaves the frame intact';
