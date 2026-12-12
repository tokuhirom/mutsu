use Test;

# In a `unit module` / `unit package` body, a value-position `BEGIN` that
# ends with one of the unit's own variables runs at the module's parse, as it
# does in a unit without `unit`, so the later `BEGIN`s of the module are not
# held in its prologue on every load (#21466). Rakudo prints each `BEGIN`'s
# note once, at the module's compile. A `unit class` body runs as the class's
# body, so its variable's container is the one the run binds.

plan 5;

my $cache = $*TMPDIR.add("mutsu-unit-begin-value-{$*PID}-{now.Int}");
END { run 'rm', '-rf', ~$cache if $cache.e }

sub run-program(Str $code) {
    my %env = %*ENV;
    %env<XDG_CACHE_HOME> = ~$cache;
    my $proc = run $*EXECUTABLE, '-I', 't/lib/ModuleBeginReplayUnsafe', '-e', $code,
        :out, :err, :%env;
    ($proc.out.slurp(:close), $proc.err.slurp(:close).lines.grep(/begin/).join(','))
}

my $code = 'use MBRUUnitVar; use MBRUUnitPackageVar; say mbru-unit-var; say MBRUUnitPackageVar::value()';
my ($out, $err) = run-program($code);
is $out, "0\n2\n", 'the parse that compiles the modules gives the values';
is $err, 'MBRUUnitVar begin-after,MBRUUnitPackageVar begin-after',
    'each later BEGIN ran once, at the parse';
($out, $err) = run-program($code);
is "$out|$err", "0\n2\n|", 'a load from the cache runs no BEGIN';
($out, $err) = run-program($code);
is "$out|$err", "0\n2\n|", 'and so does the next one';

($out, $err) = run-program('use MBRUUnitClassVar; say MBRUUnitClassVar.value');
is $out, "2\n", "a unit class's BEGIN value is its body's variable";
