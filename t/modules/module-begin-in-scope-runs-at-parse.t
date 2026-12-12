use Test;

# A module unit's BEGIN in a block or a routine runs at the module's parse,
# as its top-level one does (ADR-21056 M1, §3 step 2): once, when the module
# is compiled. A load from the precompilation cache replays the values it left
# in the module's variables and runs no BEGIN code, as on rakudo. One with an
# effect the cache would not replay (a stash binding) still waits for the
# module's prologue, which runs it on every load.

plan 12;

my $cache = $*TMPDIR.add("mutsu-module-begin-in-scope-{$*PID}-{now.Int}");
END { run 'rm', '-rf', ~$cache if $cache.e }

sub run-program(Str $code) {
    my %env = %*ENV;
    %env<XDG_CACHE_HOME> = ~$cache;
    my $proc = run $*EXECUTABLE, '-I', 't/lib/ModuleBeginInScope', '-e', $code,
        :out, :err, :%env;
    ($proc.out.slurp(:close), $proc.err.slurp(:close).lines.grep(/begin/).join(','))
}

my ($out, $err) = run-program('use MBISBlock; say mbis-block');
is $out, "42\n", 'a module BEGIN in a block leaves its value in the unit variable';
is $err, 'MBISBlock begin', 'it ran at the compile';
($out, $err) = run-program('use MBISBlock; say mbis-block');
is $out, "42\n", 'a cached load keeps the value';
is $err, '', 'a cached load runs no BEGIN';

($out, $err) = run-program('use MBISRoutine; say mbis-routine');
is $out, "8\n", 'a module BEGIN in a block of a routine leaves its value';
is $err, 'MBISRoutine begin', 'it ran at the compile';
($out, $err) = run-program('use MBISRoutine; say mbis-routine');
is $out, "8\n", 'a cached load keeps the value';
is $err, '', 'a cached load runs no BEGIN';

# A stash binding a module BEGIN in a routine makes is there on every load.
($out, $err) = run-program('use MBISStash; say mbis-stash');
is $out, "stash\n", 'a stash binding a routine\'s BEGIN made is there';
($out, $err) = run-program('use MBISStash; say mbis-stash');
is $out, "stash\n", 'it is there on a second load too';

# A module compiled by a run-time `require` runs its nested BEGIN inside the
# frame that requires it, which keeps its own variables, cold and cached.
my $require = 'sub f { my $a = 1; { my $b = 2; require MBISRequired; $a + $b ~ MBISRequired::mbis-required() } }; say f()';
($out, $err) = run-program($require);
is $out, "3required\n", 'a run-time require of a module with a nested BEGIN leaves the frame intact';
($out, $err) = run-program($require);
is $out, "3required\n", 'so does one from the cache';
