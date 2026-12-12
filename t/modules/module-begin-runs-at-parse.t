use Test;

# A module unit's top-level BEGIN runs at the module's parse (ADR-21056 M1),
# and the values it leaves in the module's variables are theirs. A module whose
# BEGIN ran at its parse is not cached yet (ADR-21056 §3 step 3), so every load
# compiles it and the BEGIN runs at each parse, as it ran on each load before.

plan 8;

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
is $out, "42\n", 'a second load keeps the value';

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

# A stash binding a module BEGIN makes is there on every load.
($out, $err) = run-program('use MBAPStash; say MBAPStash::hello()');
is $out, "stash\n", 'a stash binding a module BEGIN made is there';
($out, $err) = run-program('use MBAPStash; say MBAPStash::hello()');
is $out, "stash\n", 'it is there on a second load too';
