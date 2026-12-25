use Test;

# A module whose token is compiled before the module's own multi family is
# registered loads from the precompilation cache as it does without one
# (#24206).
plan 2;

my $lib   = $*PROGRAM.parent(2).add('lib').absolute;
my $cache = $*TMPDIR.add("mutsu-token-later-multi-{$*PID}-{now.Num}");
$cache.mkdir;
LEAVE { run 'rm', '-rf', $cache.absolute }

my %env = %*ENV, XDG_CACHE_HOME => $cache.absolute;
for 'compiled', 'read from the cache' -> $how {
    my $run = run $*EXECUTABLE, '-I', $lib, '-e',
        'use TokenNamesLaterMulti; print describe(1), describe("a")', :out, :err, :%env;
    is $run.out.slurp(:close), 'intstr', "the multi family of a module $how";
}
